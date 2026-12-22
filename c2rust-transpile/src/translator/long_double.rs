//! This module implements the parts of the `long double` C ABI that differ from
//! passing around the `f128::f128` that it is translated to.
//! It requires the use of the `c2rust-long-double` crate.

use super::*;
use crate::c_ast::CFloatingKind;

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
