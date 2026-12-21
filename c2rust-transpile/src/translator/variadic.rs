use super::*;

#[derive(Copy, Clone, Debug)]
pub enum VaPart {
    Start(CDeclId),
    End(CDeclId),
    Copy(CDeclId, CDeclId),
}

macro_rules! match_or {
    ([$e:expr] $p:pat => $r:tt) => {
        let $r = match $e {
            $p => $r,
            _ => return None,
        };
    };
    ([$e:expr] $p:pat if $g:expr => $r:tt) => {
        let $r = match $e {
            $p if $g => $r,
            _ => return None,
        };
    };
}

pub fn mk_va_list_ty(edition: RustEdition, lifetime: Option<&str>) -> Box<Type> {
    // This was updated in <https://github.com/rust-lang/rust/pull/141980>,
    // first changed in `nightly-2025-12-07`.
    // `VaListImpl` was removed.
    let name = if edition < Edition2024 {
        "VaListImpl"
    } else {
        "VaList"
    };
    let lifetime_args = match lifetime {
        None => vec![],
        Some(lifetime) => vec![mk().lifetime(lifetime)],
    };
    mk().abs_path_ty(vec![
        mk().path_segment("core"),
        mk().path_segment("ffi"),
        mk().path_segment_with_args(name, mk().angle_bracketed_args(lifetime_args)),
    ])
}

pub fn mk_va_list_copy(edition: RustEdition, va_list: Box<Expr>) -> Box<Expr> {
    // This was updated in <https://github.com/rust-lang/rust/pull/141980>,
    // first changed in `nightly-2025-12-07`.
    // `VaListImpl` was removed and `.as_va_list()` was replaced with `.clone()`.
    let name = if edition < Edition2024 {
        "as_va_list"
    } else {
        "clone"
    };
    mk().method_call_expr(va_list, name, vec![])
}

impl<'c> Translation<'c> {
    /// Returns true iff `va_start`, `va_end`, or `va_copy` may be called on `decl_id`.
    pub fn is_va_decl(&self, decl_id: CDeclId) -> bool {
        let fn_ctx = self.function_context.borrow();
        if let Some(ref decls) = fn_ctx.va_list_decl_ids {
            decls.contains(&decl_id)
        } else {
            false
        }
    }

    pub fn match_vastart(&self, expr: CExprId) -> Option<CDeclId> {
        // struct-based va_list (e.g. x86_64)
        fn match_vastart_struct(ast_context: &TypedAstContext, expr: CExprId) -> Option<CDeclId> {
            match_or! { [ast_context.index_unwrap_parens(expr).kind]
            CExprKind::ImplicitCast(_, e, _, _, _) => e }
            match_or! { [ast_context.index_unwrap_parens(e).kind]
            CExprKind::DeclRef(_, va_id, _) => va_id }
            Some(va_id)
        }

        // struct-based va_list (e.g. x86_64) where va_list is accessed as a struct member
        // supporting this pattern is necessary to transpile apache httpd
        fn match_vastart_struct_member(
            ast_context: &TypedAstContext,
            expr: CExprId,
        ) -> Option<CDeclId> {
            match_or! { [ast_context.index_unwrap_parens(expr).kind]
            CExprKind::ImplicitCast(_, me, _, _, _) => me }
            match_or! { [ast_context.index_unwrap_parens(me).kind]
            CExprKind::Member(_, e, _, _, _) => e }
            match_or! { [ast_context.index_unwrap_parens(e).kind]
            CExprKind::DeclRef(_, va_id, _) => va_id }
            Some(va_id)
        }

        // struct-based va_list (e.g. x86_64) where va_list is accessed as a member of a struct pointer
        // supporting this pattern is necessary to transpile [graphviz](https://gitlab.com/graphviz/graphviz/-/blob/5.0.0/lib/sfio/sftable.c#L321)
        fn match_vastart_struct_pointer_member(
            ast_context: &TypedAstContext,
            expr: CExprId,
        ) -> Option<CDeclId> {
            match_or! { [ast_context.index_unwrap_parens(expr).kind]
            CExprKind::ImplicitCast(_, me, _, _, _) => me }
            match_or! { [ast_context.index_unwrap_parens(me).kind]
            CExprKind::Member(_, ie, _, _, _) => ie }
            match_or! { [ast_context.index_unwrap_parens(ie).kind]
            CExprKind::ImplicitCast(_, e, _, _, _) => e }
            match_or! { [ast_context.index_unwrap_parens(e).kind]
            CExprKind::DeclRef(_, va_id, _) => va_id }
            Some(va_id)
        }

        // char pointer-based va_list (e.g. x86)
        fn match_vastart_pointer(ast_context: &TypedAstContext, expr: CExprId) -> Option<CDeclId> {
            match_or! { [ast_context.index_unwrap_parens(expr).kind]
            CExprKind::DeclRef(_, va_id, _) => va_id }
            Some(va_id)
        }

        match_vastart_struct(&self.ast_context, expr)
            .or_else(|| match_vastart_pointer(&self.ast_context, expr))
            .or_else(|| match_vastart_struct_member(&self.ast_context, expr))
            .or_else(|| match_vastart_struct_pointer_member(&self.ast_context, expr))
    }

    pub fn match_vaend(&self, expr: CExprId) -> Option<CDeclId> {
        self.match_vastart(expr)
    }

    pub fn match_vacopy(&self, dst_expr: CExprId, src_expr: CExprId) -> Option<(CDeclId, CDeclId)> {
        let dst_id = self.match_vastart(dst_expr);
        let src_id = self.match_vastart(src_expr);
        if let (Some(did), Some(sid)) = (dst_id, src_id) {
            return Some((did, sid));
        }
        None
    }

    pub fn match_vapart(&self, expr: CExprId) -> Option<VaPart> {
        match_or! { [self.ast_context.index_unwrap_parens(expr).kind]
        CExprKind::Call(_, func, ref args) => (func, args) }
        match_or! { [self.ast_context.index_unwrap_parens(func).kind]
        CExprKind::ImplicitCast(_, fexp, CastKind::BuiltinFnToFnPtr, _, _) => fexp }
        match_or! { [self.ast_context.index_unwrap_parens(fexp).kind]
        CExprKind::DeclRef(_, decl_id, _) => decl_id }
        match_or! { [self.ast_context[decl_id].kind]
        CDeclKind::Function { ref name, .. } => name }
        match name as &str {
            "__builtin_va_start" => {
                if args.len() != 2 {
                    return None;
                }
                self.match_vastart(args[0]).map(VaPart::Start)
            }

            "__builtin_va_copy" => {
                if args.len() != 2 {
                    return None;
                }
                self.match_vacopy(args[0], args[1])
                    .map(|(did, sid)| VaPart::Copy(did, sid))
            }

            "__builtin_va_end" => {
                if args.len() != 1 {
                    return None;
                }
                self.match_vaend(args[0]).map(VaPart::End)
            }

            _ => None,
        }
    }

    pub fn convert_vaarg(
        &self,
        ctx: ExprContext,
        ty: CQualTypeId,
        val_id: CExprId,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        if !self.tcfg.translate_valist {
            return Err(format_err!("Variable argument list translation is not enabled.").into());
        }

        let val = self.convert_expr(ctx.used(), val_id, None)?;

        enum VaArgCastKind {
            Cast(Box<Type>),
            Enum(CDeclId),
            Transmute(Box<Type>),
        }

        let mut arg_ty: Option<Box<Type>> = None;
        let mut cast_kind = None;

        match self.ast_context.resolve_type(ty.ctype).kind {
            CTypeKind::Enum(enum_id) => {
                let underlying_type_id = self.enum_underlying_type(enum_id);
                cast_kind = Some(VaArgCastKind::Enum(enum_id));
                arg_ty = Some(self.convert_type(underlying_type_id.ctype).unwrap());
            }

            CTypeKind::Pointer(p) => {
                // ty is a pointer type
                let resolved_ctype = self.ast_context.resolve_type(p.ctype);

                // The current implementation of the C-variadics feature doesn't allow us to
                // return `Option<fn(...) -> _>` from `VaList::arg`, so we detect function pointers
                // and construct the corresponding unsafe type `* mut fn(...) -> _`.
                if let CTypeKind::Function(ret, ref params, is_variadic, is_noreturn, _) =
                    resolved_ctype.kind
                {
                    // ty is a function pointer type -> build Rust unsafe function pointer type
                    let opt_ret = if is_noreturn { None } else { Some(ret) };

                    let fn_ty = self.type_converter.borrow_mut().convert_function(
                        &self.ast_context,
                        opt_ret,
                        params,
                        is_variadic,
                    )?;

                    cast_kind = Some(VaArgCastKind::Transmute(self.convert_type(ty.ctype)?));
                    arg_ty = Some(mk().set_mutbl(p.mutability()).ptr_ty(fn_ty));
                } else if self.ast_context.is_forward_declared_type(p.ctype) {
                    cast_kind = Some(VaArgCastKind::Cast(self.convert_type(ty.ctype).unwrap()));
                    arg_ty = Some(
                        mk().mutbl()
                            .ptr_ty(mk().abs_path_ty(vec!["core", "ffi", "c_void"])),
                    );
                }
            }

            _ => {}
        }

        let arg_ty = arg_ty.unwrap_or_else(|| self.convert_type(ty.ctype).unwrap());

        // This was updated in <https://github.com/rust-lang/rust/pull/155614>,
        // first changed in `nightly-2026-04-24`.
        // `VaList::arg` was renamed to `VaList::next_arg`.
        // Edition 2021 still targets an older toolchain that only knows the old name.
        let arg_method = if self.tcfg.edition < Edition2024 {
            "arg"
        } else {
            "next_arg"
        };

        Ok(val.and_then(|val| {
            let path = mk().path_segment_with_args(
                mk().ident(arg_method),
                mk().angle_bracketed_args(vec![arg_ty]),
            );
            let mut val = mk().method_call_expr(val, path, vec![]);

            if !ctx.is_used() {
                WithStmts::new(
                    vec![mk().semi_stmt(val)],
                    self.panic_or_err("convert_vaarg unused"),
                )
            } else {
                if let Some(cast_kind) = cast_kind {
                    val = match cast_kind {
                        VaArgCastKind::Cast(ty) => mk().cast_expr(val, ty),
                        VaArgCastKind::Enum(enum_id) => {
                            self.enum_constructor_expr(enum_id, val, false)
                        }
                        VaArgCastKind::Transmute(ty) => {
                            // An enclosing cast or field access may prevent
                            // inference of the transmute's destination type.
                            // For `callbacks.fn = va_arg(arg, char_to_int_fp)`, emit
                            // `transmute::<_, char_to_int_fp>(arg.arg::<*mut Fn>())
                            // as Option<Fn>`, where Fn abbreviates the underlying
                            // `unsafe extern "C" fn(c_char) -> c_int` signature.
                            // With `transmute::<_, _>(...)`, inference fails:
                            // the `as` cast does not determine its input type.
                            transmute_expr(mk().infer_ty(), ty, val)
                        }
                    };
                }

                WithStmts::new_val(val)
            }
        }))
    }

    /// Update the current function context by
    /// * enabling the C variadics feature
    /// * naming the Rust function argument that corresponds to the ellipsis in the original C function
    /// * building a list of variable declarations to be translated into the current Rust `va_list` type.
    ///
    /// Returns the name of the `VaList` function argument for convenience.
    pub fn register_va_decls(&self, body: CStmtId) -> String {
        self.use_feature("c_variadic");

        let va_list_arg_name = self
            .renamer
            .borrow_mut()
            .pick_name("c2rust_args", Namespaces::values());

        // collect `va_list` variables that are `va_start`ed, `va_end`ed, or `va_copied`.
        let mut va_list_decl_ids: IndexSet<CDeclId> = IndexSet::new();

        for s in DFExpr::new(&self.ast_context, body.into()) {
            if let SomeId::Expr(e) = s {
                if let Some(part) = self.match_vapart(e) {
                    let id = match part {
                        VaPart::Start(va_id) | VaPart::End(va_id) => va_id,
                        VaPart::Copy(dst_va_id, _src_va_id) => dst_va_id,
                    };
                    va_list_decl_ids.insert(id);
                }
            }
        }

        // update current function context
        let mut fn_ctx = self.function_context.borrow_mut();
        fn_ctx.va_list_arg_name = Some(va_list_arg_name.clone());
        fn_ctx.va_list_decl_ids = Some(va_list_decl_ids);

        va_list_arg_name
    }
}
