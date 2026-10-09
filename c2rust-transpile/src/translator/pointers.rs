use c2rust_ast_builder::{mk, properties::Mutability};
use c2rust_ast_exporter::clang_ast::LRValue;
use c2rust_rust_tools::RustEdition;
use failure::{err_msg, format_err};
use syn::{BinOp, Expr, Type, UnOp};

use crate::c_ast::CUnOp;
use crate::translator::IdOrExpr;
use crate::{
    diagnostics::{TranslationError, TranslationErrorKind, TranslationResult},
    format_translation_err,
    translator::{
        cast_int, neg_expr, transmute_expr, unwrap_function_pointer, ExprContext, Translation,
    },
    with_stmts::WithStmts,
    CExprId, CExprKind, CLiteral, CQualTypeId, CTypeId, CTypeKind, CastKind, ExternCrate,
};

impl<'c> Translation<'c> {
    pub fn convert_address_of(
        &self,
        mut ctx: ExprContext,
        cqual_type: CQualTypeId,
        arg: CExprId,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let arg_kind = &self.ast_context.index_unwrap_parens(arg).kind;

        match arg_kind {
            // C99 6.5.3.2 para 4
            CExprKind::Unary(_, CUnOp::Deref, target, _) => {
                return self.convert_expr(ctx, *target, None)
            }
            // Array subscript functions as a deref too.
            &CExprKind::ArraySubscript(result_type_id, lhs, rhs, _) => {
                return self.convert_array_subscript(
                    ctx.address_needed(),
                    Some(cqual_type),
                    result_type_id,
                    lhs,
                    rhs,
                    LRValue::RValue, // if we bypass the deref, we stay an RValue
                    false,           // don't deref, keep as pointer
                );
            }
            // An AddrOf DeclRef/Member is safe to not decay
            // if the translator isn't already giving a hard yes to decaying (ie, BitCasts).
            // So we only convert default to no decay.
            CExprKind::DeclRef(..) | CExprKind::Member(..) => ctx.decay_ref.set_default_to_no(),
            _ => (),
        }

        let val = self.convert_expr(ctx.address_needed(), arg, None)?;

        // & becomes a no-op when applied to a function.
        if self.ast_context.is_function_pointer(cqual_type.ctype) {
            return Ok(val.map(|x| mk().call_expr(mk().ident_expr("Some"), vec![x])));
        }

        let arg_cty = arg_kind
            .get_qual_type()
            .ok_or_else(|| format_err!("bad source type"))?;

        self.convert_address_of_common(ctx, Some(arg), arg_cty, cqual_type, val, false)
    }

    pub fn convert_array_to_pointer_decay(
        &self,
        ctx: ExprContext,
        source_cty: CQualTypeId,
        target_cty: CQualTypeId,
        val: WithStmts<Box<Expr>>,
        expr: Option<CExprId>,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        // Because va_list is sometimes defined as a single-element
        // array in order for it to allocate memory as a local variable
        // and to be a pointer as a function argument we would get
        // spurious casts when trying to treat it like a VaList which
        // has reference semantics.
        if self.ast_context.is_va_list(target_cty.ctype) {
            return Ok(val);
        }

        let source_ty_kind = &self.ast_context.resolve_type(source_cty.ctype).kind;

        // Variable length arrays are already represented as pointers.
        if let CTypeKind::VariableArray(..) = source_ty_kind {
            return Ok(val);
        }

        self.convert_address_of_common(ctx, expr, source_cty, target_cty, val, true)
    }

    fn convert_address_of_common(
        &self,
        ctx: ExprContext,
        arg: Option<CExprId>,
        arg_cty: CQualTypeId,
        pointer_cty: CQualTypeId,
        mut val: WithStmts<Box<Expr>>,
        is_array_decay: bool,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let arg_expr_kind = arg.map(|arg| {
            let arg = self.ast_context.unwrap_predefined_ident(arg);
            &self.ast_context.index_unwrap_parens(arg).kind
        });
        let pointee_cty = self
            .ast_context
            .get_pointee_qual_type(pointer_cty.ctype)
            .ok_or_else(|| TranslationError::generic("Address-of should return a pointer"))?;
        let arg_is_macro = arg.map_or(false, |arg| self.expr_is_expanded_macro(ctx, arg, None));

        let mut needs_cast = false;
        let mut ref_cast_pointee_ty = None;
        let mutbl = if ctx.is_const() && !pointee_cty.qualifiers.is_const {
            // const contexts aren't able to use &mut, so we work around that
            // by using & and an extra cast through & to *const to *mut
            // TODO: Rust 1.83: Allowed, so this can be removed.
            needs_cast = true;
            Mutability::Immutable
        } else {
            pointee_cty.mutability()
        };

        // Narrow string literals are translated directly as `[u8; N]` literals when their address
        // is taken, without the transmute. String/byte literals are already references in Rust.
        if let (
            Some(&CExprKind::Literal(literal_cty, CLiteral::String(_, element_size @ 1))),
            false,
        ) = (arg_expr_kind, arg_is_macro)
        {
            if is_array_decay {
                val = val.map(|val| mk().method_call_expr(val, "as_ptr", vec![]));
            } else {
                let size = self.ast_context.array_len(literal_cty.ctype) * element_size as usize;
                ref_cast_pointee_ty =
                    Some(mk().array_ty(mk().ident_ty("u8"), mk().lit_expr(size as u128)));
            }
            needs_cast = true;
        }
        // Values that translate into const temporaries can't be raw-borrowed in Rust.
        // They must be regular-borrowed first, which will extend the lifetime to static.
        else if arg_is_macro || matches!(arg_expr_kind, Some(CExprKind::Literal(..))) {
            if !pointee_cty.qualifiers.is_const {
                return Err("taking mutable address of string literal or macro".into());
            }

            let arg_cty_kind = &self.ast_context.resolve_type(arg_cty.ctype).kind;

            if is_array_decay {
                val = val.map(|val| mk().method_call_expr(val, "as_ptr", vec![]));

                // If the target pointee type is different from the source element type,
                // then we need to cast the ptr type as well.
                if arg_cty_kind.element_ty().map_or(false, |arg_element_cty| {
                    arg_element_cty != pointee_cty.ctype
                }) {
                    needs_cast = true;
                }
            } else {
                val = val.map(|val| mk().borrow_expr(val));

                // Add an intermediate reference-to-pointer cast if the context needs
                // reference-to-pointer decay, or if another cast follows.
                if ctx.decay_ref.is_yes() || needs_cast {
                    ref_cast_pointee_ty = Some(self.convert_pointee_type(arg_cty.ctype)?);
                }
            }
        } else {
            self.use_feature("raw_ref_op");
            val = val.map(|val| mk().set_mutbl(mutbl).raw_borrow_expr(val));

            if is_array_decay {
                // TODO: Call `ptr::as_[mut]_ptr` instead once that is available.
                // (`array_ptr_get` feature added to nightly in January 2024)
                needs_cast = true;
            }
        }

        // Perform an intermediate reference-to-pointer cast if needed.
        // TODO: Rust 1.76: Use `ptr::from_ref`.
        if let Some(pointee_ty) = ref_cast_pointee_ty {
            val = val.map(|val| mk().cast_expr(val, mk().set_mutbl(mutbl).ptr_ty(pointee_ty)));
        }

        // Perform a final cast to the target type if needed.
        if needs_cast {
            let pointer_ty = self.convert_type(pointer_cty.ctype)?;
            val = val.map(|val| mk().cast_expr(val, pointer_ty));
        }

        Ok(val)
    }

    pub fn convert_deref(
        &self,
        ctx: ExprContext,
        cqual_type: CQualTypeId,
        arg: CExprId,
        lrvalue: LRValue,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        if matches!(lrvalue, LRValue::LValue)
            && !cqual_type.qualifiers.is_const
            && ctx.converting_macro().is_some()
        {
            return Err("mutable lvalues are not supported inside macros".into());
        }

        let arg_expr_kind = &self.ast_context.index_unwrap_parens(arg).kind;

        if let &CExprKind::Unary(_, CUnOp::AddressOf, arg, _) = arg_expr_kind {
            return self.convert_expr(ctx, arg, None);
        }

        self.convert_expr(ctx.not_address_needed(), arg, None)?
            .try_map(|val: Box<Expr>| {
                if let CTypeKind::Function(..) =
                    self.ast_context.resolve_type(cqual_type.ctype).kind
                {
                    Ok(unwrap_function_pointer(val))
                } else if let Some(_vla) =
                    self.make_variable_array_size_multiplier(cqual_type.ctype)
                {
                    Ok(val)
                } else {
                    Ok(mk().unary_expr(UnOp::Deref(Default::default()), val))
                }
            })
    }

    pub fn convert_array_subscript(
        &self,
        ctx: ExprContext,
        expected_type_id: Option<CQualTypeId>,
        result_type_id: CQualTypeId,
        lhs: CExprId,
        rhs: CExprId,
        lrvalue: LRValue,
        deref: bool,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        if matches!(lrvalue, LRValue::LValue)
            && !result_type_id.qualifiers.is_const
            && ctx.converting_macro().is_some()
        {
            return Err("mutable lvalues are not supported inside macros".into());
        }

        let (pointer_id, offset_id) = if self.ast_context.expr_is_indexable(lhs) {
            (lhs, rhs)
        } else {
            (rhs, lhs)
        };

        let pointer_kind = &self.ast_context.index_unwrap_parens(pointer_id).kind;
        let pointer_type_id = pointer_kind
            .get_type()
            .ok_or_else(|| format_err!("pointer_id bad type"))?;
        let pointer_type_kind = &self.ast_context.resolve_type(pointer_type_id).kind;

        if pointer_type_kind.is_vector() {
            return Err(TranslationError::from(
                err_msg("Attempting to index a vector type")
                    .context(TranslationErrorKind::OldLLVMSimd),
            ));
        }

        let simple_index_array = if ctx.is_address_needed() {
            // We can't necessarily index into an array if we're using
            // that element to compute an address.
            None
        } else {
            match pointer_kind {
                &CExprKind::ImplicitCast(_, array_id, CastKind::ArrayToPointerDecay, _, _) => {
                    match self.ast_context.index_unwrap_parens(array_id).kind {
                        CExprKind::Member(_, _, field_decl, _, _)
                            if self
                                .potential_flexible_array_members
                                .borrow()
                                .contains(&field_decl) =>
                        {
                            None
                        }
                        ref kind => {
                            let type_id =
                                kind.get_type().ok_or_else(|| format_err!("bad arr type"))?;
                            match self.ast_context.resolve_type(type_id).kind {
                                // These get translated to 0-element arrays, this avoids the bounds check
                                // that using an array subscript in Rust would cause
                                CTypeKind::IncompleteArray(_) => None,
                                _ => Some(array_id),
                            }
                        }
                    }
                }
                _ => None,
            }
        };

        if let Some(array_id) = simple_index_array {
            // If the LHS just underwent an implicit cast from array to pointer, bypass that
            // to make an actual Rust indexing operation

            let array_kind = &self.ast_context.index_unwrap_parens(array_id).kind;
            let array_type_id = array_kind
                .get_type()
                .ok_or_else(|| format_err!("bad arr type"))?;
            let array_type_kind = &self.ast_context.resolve_type(array_type_id).kind;
            let var_elt_type_id = match *array_type_kind {
                CTypeKind::ConstantArray(..) => None,
                CTypeKind::IncompleteArray(..) => None,
                CTypeKind::VariableArray(elt, _) => Some(elt),
                ref other => panic!("Unexpected array type {:?}", other),
            };

            let array_rs = self.convert_expr(ctx.not_address_needed(), array_id, None)?;

            let val = if let Some(elt_type_id) = var_elt_type_id {
                let target_type_id = self.ast_context.type_for_kind(&CTypeKind::SSize);
                let offset_rs = self.convert_expr_with_cast(
                    ctx.not_address_needed(),
                    CQualTypeId::new(target_type_id),
                    offset_id,
                )?;
                let mut expr_rs = array_rs.zip(offset_rs).and_then(|(array_rs, offset_rs)| {
                    self.make_pointer_offset(array_rs, offset_rs, elt_type_id, false)
                });

                let elt_type_kind = &self.ast_context.resolve_type(elt_type_id).kind;

                // Don't dereference the offset if we're still within the variable portion
                if deref && !matches!(elt_type_kind, &CTypeKind::VariableArray(_, Some(_))) {
                    expr_rs = expr_rs
                        .map(|expr_rs| mk().unary_expr(UnOp::Deref(Default::default()), expr_rs));
                }

                expr_rs
            } else {
                let target_type_id = self.ast_context.type_for_kind(&CTypeKind::Size);
                let offset_rs = self.convert_expr_with_cast(
                    ctx.not_address_needed(),
                    CQualTypeId::new(target_type_id),
                    offset_id,
                )?;
                array_rs
                    .zip(offset_rs)
                    .map(|(array_rs, offset_rs)| mk().index_expr(array_rs, offset_rs))
            };

            Ok(val)
        } else {
            // Determine the type of element being indexed
            let pointee_type_id = match self.ast_context.resolve_type(pointer_type_id).kind {
                CTypeKind::Pointer(id) => id,
                _ => {
                    return Err(format_err!(
                        "Subscript applied to non-pointer: {:?}",
                        pointer_type_id
                    )
                    .into());
                }
            };

            // LHS must be ref decayed for the offset method call's self param
            let pointer_rs =
                self.convert_expr(ctx.not_address_needed().decay_ref(), pointer_id, None)?;
            let target_type_id = self.ast_context.type_for_kind(&CTypeKind::SSize);
            let offset_rs = self.convert_expr_with_cast(
                ctx.not_address_needed(),
                CQualTypeId::new(target_type_id),
                offset_id,
            )?;

            let mut val = pointer_rs
                .zip(offset_rs)
                .and_then(|(pointer_rs, offset_rs)| {
                    self.make_pointer_offset(pointer_rs, offset_rs, pointee_type_id.ctype, false)
                });

            let pointee_type_kind = &self.ast_context.resolve_type(pointee_type_id.ctype).kind;

            // Don't dereference the offset if we're still within the variable portion
            if deref && !matches!(pointee_type_kind, &CTypeKind::VariableArray(_, Some(_))) {
                val = val.map(|val| mk().unary_expr(UnOp::Deref(Default::default()), val));
            }

            if lrvalue.is_rvalue() {
                let source_type_id = if deref {
                    pointee_type_id
                } else {
                    let pointer_type_id = self
                        .ast_context
                        .type_for_kind(&CTypeKind::Pointer(pointee_type_id));
                    CQualTypeId::new(pointer_type_id)
                };
                val = self.make_cast(
                    ctx,
                    source_type_id,
                    expected_type_id.unwrap_or(source_type_id),
                    val,
                )?;
            }

            Ok(val)
        }
    }

    /// Translate a pointer offset expression.
    pub(crate) fn convert_pointer_offset(
        &self,
        ctx: ExprContext,
        pointer: impl Into<IdOrExpr>,
        offset: impl Into<IdOrExpr>,
        neg: bool,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let pointer = pointer.into();
        let pointer_type_id = pointer
            .type_id(&self.ast_context)
            .ok_or_else(|| format_err!("Invalid expression type"))?;
        let pointer_type_kind = &self.ast_context.resolve_type(pointer_type_id.ctype).kind;
        let pointee_type_id = match *pointer_type_kind {
            CTypeKind::Pointer(pointee_type_id) => pointee_type_id,
            // Variable arrays are represented as mutable pointers.
            CTypeKind::VariableArray(element_type_id, _) => CQualTypeId::new(element_type_id),
            _ => panic!("pointer argument does not have pointer type kind"),
        };

        // When we use methods on pointers (ie wrapping_offset_from or offset)
        // we must ensure we have an explicit raw ptr for the self param, as
        // self references do not decay
        let pointer_rs = self.convert_expr(ctx.not_address_needed().decay_ref(), pointer, None)?;

        let offset = offset.into();
        let isize_type_id = self.ast_context.type_for_kind(&CTypeKind::IntPtr);
        let offset_rs = self.convert_expr_with_cast(
            ctx.not_address_needed(),
            CQualTypeId::new(isize_type_id),
            offset,
        )?;

        Ok(pointer_rs
            .zip(offset_rs)
            .and_then(|(pointer_rs, offset_rs)| {
                self.make_pointer_offset(pointer_rs, offset_rs, pointee_type_id.ctype, neg)
            }))
    }

    /// Creates a pointer offset expression. Assumes that `offset_rs` is of type `isize`.
    pub(crate) fn make_pointer_offset(
        &self,
        pointer_rs: Box<Expr>,
        mut offset_rs: Box<Expr>,
        pointee_type_id: CTypeId,
        neg: bool,
    ) -> WithStmts<Box<Expr>> {
        if let Some(mul) = self.make_variable_array_size_multiplier(pointee_type_id) {
            let mul = cast_int(mul, "isize", false);
            offset_rs = mk().binary_expr(BinOp::Mul(Default::default()), offset_rs, mul);
        }

        if neg {
            offset_rs = neg_expr(offset_rs);
        }

        WithStmts::new_val(mk().method_call_expr(pointer_rs, "offset", vec![offset_rs]))
            .set_unsafe()
    }

    /// Translate a pointer difference expression.
    pub(crate) fn convert_pointer_difference(
        &self,
        ctx: ExprContext,
        lhs: impl Into<IdOrExpr>,
        rhs: impl Into<IdOrExpr>,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let lhs = lhs.into();
        let rhs = rhs.into();
        let rhs_type_id = rhs
            .type_id(&self.ast_context)
            .ok_or_else(|| format_err!("Invalid expression type"))?;
        let Some(rhs_pointee_type_id) = self.ast_context.get_pointee_qual_type(rhs_type_id.ctype) else {
            panic!("rhs argument does not have pointer type kind");
        };

        // When we use methods on pointers (ie wrapping_offset_from or offset)
        // we must ensure we have an explicit raw ptr for the self param, as
        // self references do not decay
        let lhs_rs = self.convert_expr(ctx.decay_ref(), lhs, None)?;
        let rhs_rs = self.convert_expr(ctx, rhs, None)?;

        let mut expr_rs = lhs_rs
            .zip(rhs_rs)
            .map(|(lhs_rs, rhs_rs)| mk().method_call_expr(lhs_rs, "offset_from", vec![rhs_rs]))
            .set_unsafe();

        // If the pointee is a variable array type, the actual pointee type used by `offset_from`
        // will be its element type rather than the whole array. So we need to divide by the
        // variable holding the length of the array.
        if let Some(sz) = self.make_variable_array_size_multiplier(rhs_pointee_type_id.ctype) {
            let div_rs = cast_int(sz, "isize", false);
            expr_rs = expr_rs
                .map(|expr_rs| mk().binary_expr(BinOp::Div(Default::default()), expr_rs, div_rs));
        }

        Ok(expr_rs)
    }

    /// Construct an expression for a NULL at any type, including forward declarations,
    /// function pointers, and normal pointers.
    pub fn null_ptr(&self, type_id: CTypeId) -> TranslationResult<Box<Expr>> {
        if self.ast_context.is_function_pointer(type_id) {
            return Ok(mk().path_expr(vec!["None"]));
        }

        let pointer_qty = self
            .ast_context
            .get_pointee_qual_type(type_id)
            .ok_or_else(|| TranslationError::generic("null_ptr requires a pointer"))?;

        let func = if pointer_qty.qualifiers.is_const {
            "null"
        } else {
            "null_mut"
        };
        let pointee_ty = self.convert_pointee_type(pointer_qty.ctype)?;
        let type_args = mk().angle_bracketed_args(vec![pointee_ty]);
        let val = mk().call_expr(
            mk().abs_path_expr(vec![
                mk().path_segment("core"),
                mk().path_segment("ptr"),
                mk().path_segment_with_args(func, type_args),
            ]),
            vec![],
        );

        Ok(val)
    }

    fn convert_pointee_type(&self, type_id: CTypeId) -> TranslationResult<Box<Type>> {
        self.import_type(type_id);

        self.type_converter
            .borrow_mut()
            .convert_pointee(&self.ast_context, type_id)
    }

    pub fn convert_pointer_to_pointer_cast(
        &self,
        source_cty: CQualTypeId,
        target_cty: CQualTypeId,
        val: WithStmts<Box<Expr>>,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        if self.ast_context.is_function_pointer(target_cty.ctype)
            || self.ast_context.is_function_pointer(source_cty.ctype)
        {
            let source_ty = self
                .type_converter
                .borrow_mut()
                .convert(&self.ast_context, source_cty.ctype)?;
            let target_ty = self
                .type_converter
                .borrow_mut()
                .convert(&self.ast_context, target_cty.ctype)?;

            if source_ty == target_ty {
                return Ok(val);
            }

            self.import_type(source_cty.ctype);
            self.import_type(target_cty.ctype);

            Ok(val.and_then(|val| {
                WithStmts::new_val(transmute_expr(source_ty, target_ty, val)).set_unsafe()
            }))
        } else {
            // Normal case
            let target_ty = self.convert_type(target_cty.ctype)?;
            Ok(val.map(|val| mk().cast_expr(val, target_ty)))
        }
    }

    /// Makes a cast from an integer, enum or boolean type to a pointer.
    pub fn convert_integral_to_pointer_cast(
        &self,
        ctx: ExprContext,
        source_cty: CQualTypeId,
        target_cty: CQualTypeId,
        val: WithStmts<Box<Expr>>,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let source_ty_kind = &self.ast_context.resolve_type(source_cty.ctype).kind;
        let target_ty = self.convert_type(target_cty.ctype)?;

        if self.ast_context.is_function_pointer(target_cty.ctype) {
            if ctx.is_const() {
                return Err(format_translation_err!(
                    None,
                    "cannot transmute integers to Option<fn ...> in `const` context",
                ));
            }

            self.use_crate(ExternCrate::Libc);
            Ok(val.and_then(|mut val| {
                // First cast the integer to pointer size
                let intptr_t = mk().abs_path_ty(vec!["libc", "intptr_t"]);
                val = mk().cast_expr(val, intptr_t.clone());

                WithStmts::new_val(transmute_expr(intptr_t, target_ty, val)).set_unsafe()
            }))
        }
        // Rust 1.90: `const_strict_provenance` feature added
        // Rust 1.91: stabilized
        else if ctx.is_const() && self.tcfg.edition < RustEdition::Edition2024 {
            if source_ty_kind.is_bool() {
                self.use_crate(ExternCrate::Libc);
                Ok(val.map(|mut val| {
                    // First cast the boolean to pointer size
                    val = mk().cast_expr(val, mk().abs_path_ty(vec!["libc", "size_t"]));
                    mk().cast_expr(val, target_ty)
                }))
            } else if let &CTypeKind::Enum(enum_id) = source_ty_kind {
                val.and_then_try(|val| self.convert_cast_from_enum(ctx, enum_id, target_cty, val))
            } else {
                Ok(val.map(|val| mk().cast_expr(val, target_ty)))
            }
        } else {
            // First cast the value to `usize`.
            let source_type_kind = &self.ast_context.resolve_type(source_cty.ctype).kind;
            let size_type_id = self.ast_context.type_for_kind(&CTypeKind::Size);

            let val = if let &CTypeKind::Enum(enum_id) = source_type_kind {
                val.and_then_try(|val| {
                    self.convert_cast_from_enum(ctx, enum_id, CQualTypeId::new(size_type_id), val)
                })?
            } else {
                let size_type_rs = self.convert_type(size_type_id)?;
                val.map(|val| mk().cast_expr(val, size_type_rs))
            };

            // Then convert the `usize` into a pointer.
            let pointee_type_id = self
                .ast_context
                .get_pointee_qual_type(target_cty.ctype)
                .expect("target type must be a pointer");
            let mutability = pointee_type_id.mutability();

            let fn_name = match self.tcfg.edition {
                RustEdition::Edition2021 => {
                    // Rust 1.76: feature name changed to `exposed_provenance[_mut]`
                    // Rust 1.84: stabilized
                    self.use_feature("strict_provenance");

                    // Rust 1.79: method name changed to `with_exposed_provenance[_mut]`
                    match mutability {
                        Mutability::Immutable => "from_exposed_addr",
                        Mutability::Mutable => "from_exposed_addr_mut",
                    }
                }
                RustEdition::Edition2024 => match mutability {
                    Mutability::Immutable => "with_exposed_provenance",
                    Mutability::Mutable => "with_exposed_provenance_mut",
                },
            };
            // Extern types are unsized, but the exposed-provenance constructors
            // require Sized pointees. Construct a c_void pointer first and cast
            // it to the opaque pointer type, which is still a thin pointer.
            let is_opaque = self
                .ast_context
                .is_forward_declared_type(pointee_type_id.ctype);
            let pointee_type_rs = if is_opaque {
                mk().abs_path_ty(vec!["core", "ffi", "c_void"])
            } else {
                self.convert_pointee_type(pointee_type_id.ctype)?
            };
            let type_args = mk().angle_bracketed_args(vec![pointee_type_rs]);
            let fn_expr = mk().abs_path_expr(vec![
                mk().path_segment("core"),
                mk().path_segment("ptr"),
                mk().path_segment_with_args(fn_name, type_args),
            ]);
            let val = val.map(|val| {
                let ptr = mk().call_expr(fn_expr, vec![val]);
                if is_opaque {
                    mk().cast_expr(ptr, target_ty)
                } else {
                    ptr
                }
            });

            Ok(val)
        }
    }

    pub fn convert_pointer_to_integral_cast(
        &self,
        ctx: ExprContext,
        source_cty: CQualTypeId,
        target_cty: CQualTypeId,
        val: WithStmts<Box<Expr>>,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        if ctx.is_const() {
            return Err(format_translation_err!(
                None,
                "cannot observe pointer values in `const` context",
            ));
        }

        let target_type_rs = self.convert_type(target_cty.ctype)?;

        if self.ast_context.is_function_pointer(source_cty.ctype) {
            let source_ty = self.convert_type(source_cty.ctype)?;

            Ok(val.and_then(|val| {
                WithStmts::new_val(transmute_expr(source_ty, target_type_rs, val)).set_unsafe()
            }))
        } else {
            // First convert the pointer to `usize`.
            let method_name = match self.tcfg.edition {
                RustEdition::Edition2021 => {
                    // Rust 1.76: feature name changed to `exposed_provenance`
                    // Rust 1.84: stabilized
                    self.use_feature("strict_provenance");

                    // Rust 1.79: method name changed to `expose_provenance`
                    "expose_addr"
                }
                RustEdition::Edition2024 => "expose_provenance",
            };

            let val = val.map(|val| mk().method_call_expr(val, method_name, vec![]));

            // Then cast the `usize` to the target type.
            let size_type_id = self.ast_context.type_for_kind(&CTypeKind::Size);
            let target_ty_kind = &self.ast_context.resolve_type(target_cty.ctype).kind;

            if let &CTypeKind::Enum(enum_decl_id) = target_ty_kind {
                val.and_then_try(|val| {
                    self.convert_cast_to_enum(
                        ctx,
                        CQualTypeId::new(size_type_id),
                        enum_decl_id,
                        val,
                    )
                })
            } else {
                Ok(val.map(|val| mk().cast_expr(val, target_type_rs)))
            }
        }
    }

    pub(crate) fn convert_pointer_is_null(
        &self,
        ctx: ExprContext,
        expr: impl Into<IdOrExpr>,
        is_null: bool,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let expr = expr.into();
        let expr_type_id = expr
            .type_id(&self.ast_context)
            .ok_or_else(|| format_err!("Invalid expression type"))?;
        let expr_rs = self.convert_expr(ctx.decay_ref(), expr, None)?;

        if self.ast_context.is_function_pointer(expr_type_id.ctype) {
            let method = if is_null { "is_none" } else { "is_some" };
            Ok(expr_rs.map(|expr_rs| mk().method_call_expr(expr_rs, method, vec![])))
        } else {
            // TODO: `pointer::is_null` becomes stably const in Rust 1.84.
            if ctx.is_const() {
                return Err(format_translation_err!(
                    None,
                    "cannot check nullity of pointer in `const` context",
                ));
            }

            Ok(expr_rs.map(|mut expr_rs| {
                expr_rs = mk().method_call_expr(expr_rs, "is_null", vec![]);

                if !is_null {
                    expr_rs = mk().unary_expr(UnOp::Not(Default::default()), expr_rs);
                }

                expr_rs
            }))
        }
    }
}
