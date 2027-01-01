//! This module implements the parts of the `long double` C ABI that differ from
//! passing around the `f128::f128` that it is translated to.
//! It requires the use of the `c2rust-long-double` crate.

use std::collections::HashSet;

use super::*;
use crate::c_ast::{CFloatingKind, SrcSpan};
use crate::diagnostics::{diag, Diagnostic};

impl TypedAstContext {
    /// Whether the target passes `long double` like the x86-64 System V ABI does.
    pub fn has_x87_long_double_abi(&self) -> bool {
        // These either use another calling convention, another `long double` format,
        // or (for x32) another `va_list` layout.
        let exceptions = ["windows", "cygwin", "uefi", "android", "ohos", "x32"];
        self.target.starts_with("x86_64")
            && !exceptions.iter().any(|part| self.target.contains(part))
    }

    /// Whether a function parameter or argument of this type is passed as a `LongDoubleArg`.
    pub fn is_long_double_arg(&self, typ: CTypeId) -> bool {
        self.resolve_type(typ).kind == CTypeKind::LongDouble && self.has_x87_long_double_abi()
    }

    /// Whether an object of this type, or something reachable from it, is incompatible with C
    /// because `long double` and `__float128` are translated to `f128::f128`.
    fn has_incompatible_long_double(&self, typ: CTypeId, visited: &mut HashSet<CDeclId>) -> bool {
        use CTypeKind::*;
        match self.resolve_type(typ).kind {
            LongDouble | Float128 => true,
            Function(ret, ref params, ..) => {
                self.has_incompatible_long_double(ret.ctype, visited)
                    || params
                        .iter()
                        .any(|param| self.has_incompatible_long_double_arg(param.ctype, visited))
            }
            Pointer(typ) | Atomic(typ) => self.has_incompatible_long_double(typ.ctype, visited),
            ConstantArray(typ, _) | IncompleteArray(typ) | VariableArray(typ, _) => {
                self.has_incompatible_long_double(typ, visited)
            }
            Struct(decl_id) | Union(decl_id) => {
                let (CDeclKind::Struct { ref fields, .. } | CDeclKind::Union { ref fields, .. }) =
                    self[decl_id].kind
                else {
                    return false;
                };
                visited.insert(decl_id)
                    && fields
                        .iter()
                        .flatten()
                        .any(|field| match self[*field].kind {
                            CDeclKind::Field { typ, .. } => {
                                self.has_incompatible_long_double(typ.ctype, visited)
                            }
                            _ => false,
                        })
            }
            _ => false,
        }
    }

    fn has_incompatible_long_double_arg(
        &self,
        typ: CTypeId,
        visited: &mut HashSet<CDeclId>,
    ) -> bool {
        !self.is_long_double_arg(typ) && self.has_incompatible_long_double(typ, visited)
    }
}

/// The type that `long double`s are passed as.
///
/// This is used for the parameters of every translated function, declaration, and function pointer,
/// so that translated and C functions can freely call each other.
pub fn mk_long_double_arg_ty() -> Box<Type> {
    mk().abs_path_ty(vec!["c2rust_long_double", "LongDoubleArg"])
}

/// Convert a translated `long double` to a `LongDoubleArg`.
pub fn mk_long_double_arg(val: Box<Expr>) -> Box<Expr> {
    let new = mk().abs_path_expr(vec!["c2rust_long_double", "LongDoubleArg", "new"]);
    mk().call_expr(new, vec![val])
}

impl<'c> Translation<'c> {
    /// Warn if a declaration that may be shared with C has an incompatible `long double`.
    ///
    /// This is not an error because it does work if both sides are translated.
    pub fn check_long_double_decl(&self, decl_id: CDeclId) {
        let visited = &mut HashSet::new();
        let decl = &self.ast_context[decl_id];
        let (name, is_incompatible) = match decl.kind {
            CDeclKind::Function {
                is_global,
                typ,
                ref name,
                ref parameters,
                body,
                ..
            } if is_global || body.is_none() => {
                // The type of a K&R function doesn't include its parameters.
                let params = self.ast_context.tys_of_params(parameters);
                let is_incompatible = self.ast_context.has_incompatible_long_double(typ, visited)
                    || params.iter().flatten().any(|param| {
                        self.ast_context
                            .has_incompatible_long_double_arg(param.ctype, visited)
                    });
                (name, is_incompatible)
            }
            CDeclKind::Variable {
                is_externally_visible: true,
                ref ident,
                typ,
                ..
            } => (
                ident,
                self.ast_context
                    .has_incompatible_long_double(typ.ctype, visited),
            ),
            _ => return,
        };
        if is_incompatible {
            self.warn_incompatible_long_double(name, &decl.loc);
        }
    }

    /// Warn if a variadic argument for a function that may be in C has an incompatible
    /// `long double`, for example a `long double *` for `scanf`.
    pub fn check_long_double_variadic_arg(&self, func: CExprId, arg: CExprId) {
        let decl = self.ast_context.fn_declref_decl(func);
        if let Some(CDeclKind::Function { body: Some(_), .. }) = decl {
            return;
        }
        let name = decl.and_then(|decl| decl.get_name());
        let arg = &self.ast_context[arg];
        let is_incompatible = arg.kind.get_type().map_or(false, |typ| {
            self.ast_context
                .has_incompatible_long_double_arg(typ, &mut HashSet::new())
        });
        if is_incompatible {
            let name = name.map_or("a function pointer", |name| name);
            self.warn_incompatible_long_double(name, &arg.loc);
        }
    }

    fn warn_incompatible_long_double(&self, name: &str, loc: &Option<SrcSpan>) {
        let loc = self
            .ast_context
            .display_loc(loc)
            .map_or(String::new(), |loc| format!(" ({loc})"));
        diag!(
            Diagnostic::LongDoubleAbi,
            "{name}{loc} uses a `long double` or `__float128` that is incompatible with C, \
            so it only works if all code that uses it is translated"
        );
    }

    /// Shadow a `LongDoubleArg` parameter with a variable of the type that the body expects.
    pub fn convert_long_double_param(
        &self,
        name: &str,
        typ: CQualTypeId,
        mutbl: Mutability,
    ) -> TranslationResult<Stmt> {
        let ty = self.convert_type(typ.ctype)?;
        let val = mk().method_call_expr(mk().ident_expr(name), "get", vec![]);
        let pat = mk().set_mutbl(mutbl).ident_pat(name);
        Ok(mk().local_stmt(Box::new(mk().local(pat, Some(ty), Some(val)))))
    }

    /// Translate `va_arg(val, long double)` or `va_arg(val, __float128)`.
    pub fn convert_long_double_vaarg(
        &self,
        ctx: ExprContext,
        ty: CQualTypeId,
        kind: CFloatingKind,
        val: WithStmts<Box<Expr>>,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        if kind != CFloatingKind::LongDouble || !self.ast_context.has_x87_long_double_abi() {
            return Err(format_translation_err!(
                None,
                "`va_arg` of `{}` is not supported for {}",
                kind.as_str(),
                self.ast_context.target,
            ));
        }

        self.use_crate(ExternCrate::C2RustLongDouble);

        let arg_ty = self.convert_type(ty.ctype)?;
        let va_arg = mk().abs_path_expr(vec![
            mk().path_segment("c2rust_long_double"),
            mk().path_segment_with_args(
                "va_arg",
                mk().angle_bracketed_args(vec![mk().infer_ty(), arg_ty]),
            ),
        ]);
        let val = val.map(|val| {
            // In edition 2021, `va_list` parameters are `VaList`s, which wrap a reference to the
            // `VaListImpl` that we need. This cast dereferences them.
            let va_list_ty = mk().mutbl().ref_ty(mk_va_list_ty(self.tcfg.edition, None));
            let va_list = mk().cast_expr(mk().mutbl().borrow_expr(val), va_list_ty);
            mk().call_expr(va_arg, vec![va_list])
        });
        Ok(self.convert_side_effects_expr(ctx, val.set_unsafe(), "convert_vaarg unused"))
    }
}
