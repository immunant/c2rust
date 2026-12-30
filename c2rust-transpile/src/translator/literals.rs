#![deny(missing_docs)]
//! This code is used to generate literal expressions of various kinds.
//! These include integer, floating, array, struct, union, enum literals.

use super::*;
use failure::format_err;
use std::{borrow::Cow, iter};
use syn::{Path, TypePath};

impl<'c> Translation<'c> {
    /// Return whether the literal can be directly translated as this type.
    pub fn literal_matches_ty(
        &self,
        target_type_id: CQualTypeId,
        literal_type_id: CQualTypeId,
        lit: &CLiteral,
        is_negated: bool,
    ) -> bool {
        let ty_kind = &self.ast_context.resolve_type(target_type_id.ctype).kind;
        match *lit {
            CLiteral::Character(value) => ty_kind
                .integer_kind()
                .is_some_and(|integer_kind| integer_kind.is_guaranteed_in_range(value, is_negated)),
            CLiteral::Floating(value, _) => {
                self.type_fits_floating_literal(target_type_id, literal_type_id, value)
            }
            CLiteral::Integer(value, _) => {
                self.type_fits_integer_literal(target_type_id, literal_type_id, value, is_negated)
            }

            _ => false,
        }
    }

    /// Convert a C literal expression to a Rust expression
    pub fn convert_literal(
        &self,
        ctx: ExprContext,
        expected_type_id: Option<CQualTypeId>,
        literal_type_id: CQualTypeId,
        lit: &CLiteral,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let ty = expected_type_id.unwrap_or(literal_type_id);

        match *lit {
            CLiteral::Integer(val, base) => self.convert_integer_literal(
                ctx,
                expected_type_id,
                literal_type_id,
                val,
                base,
                false,
            ),

            CLiteral::Character(val) => {
                let val = val as u32;
                let mut expr = match char::from_u32(val).filter(|_| {
                    // Always convert character literals as integers in patterns.
                    // Character literals have problems with typing that need to be resolved. See
                    // https://github.com/immunant/c2rust/issues/648
                    !ctx.is_pattern()
                }) {
                    Some(c) => mk().lit_expr(c),
                    None => {
                        // Fallback for characters outside of the valid Unicode range
                        if (val as i32) < 0 {
                            neg_expr(mk().lit_expr(
                                mk().int_unsuffixed_lit((val as i32).unsigned_abs() as u128),
                            ))
                        } else {
                            mk().lit_expr(mk().int_unsuffixed_lit(val as u128))
                        }
                    }
                };

                if !ctx.is_pattern() {
                    let type_rs = self.convert_type(ty.ctype)?;
                    expr = mk().cast_expr(expr, type_rs);
                }

                Ok(WithStmts::new_val(expr))
            }

            CLiteral::Floating(value, ref string) => {
                self.convert_floating_literal(ctx, expected_type_id, literal_type_id, value, string)
            }

            CLiteral::String(ref bytes, element_size) => {
                if ctx.is_pattern() {
                    return Err(TranslationError::generic(
                        "CLiteral::String is not supported in patterns",
                    ));
                }

                let bytes_padded = self.string_literal_bytes(ty.ctype, bytes, element_size);
                let len = bytes_padded.len();
                let val = mk().lit_expr(bytes_padded);

                if ctx.is_address_needed() && element_size == 1 {
                    // Unlike in C, Rust string literals are already references by default.
                    // So if the address needs to be taken, just make a bare literal and let
                    // `convert_address_of_common` cast it to the appropriate type.
                    // Strings with element_size > 1 cannot be cast from a byte literal for
                    // alignment reasons, and need a transmute.
                    Ok(WithStmts::new_val(val))
                } else {
                    // std::mem::transmute::<[u8; size], ctype>(*b"xxxx")
                    let array_ty = mk().array_ty(mk().ident_ty("u8"), mk().lit_expr(len as u128));
                    let val = transmute_expr(
                        array_ty,
                        self.convert_type(ty.ctype)?,
                        mk().unary_expr(UnOp::Deref(Default::default()), val),
                    );

                    // A transmute creates a temporary, which cannot have its address taken without
                    // creating dangling pointers. Wrap it inside an inline `const` block, so that
                    // it will be const-promoted to 'static.
                    if ctx.is_address_needed() {
                        self.use_feature("inline_const");
                        // An inline `const` block is its own safety context and does not inherit
                        // the surrounding `unsafe`, so the transmute needs an explicit `unsafe`
                        // block inside the const block rather than relying on `set_unsafe`.
                        let unsafe_transmute = mk().unsafe_block_expr(vec![mk().expr_stmt(val)]);
                        let stmts = vec![mk().expr_stmt(unsafe_transmute)];
                        let val = mk().const_block_expr(mk().const_block(stmts));
                        Ok(WithStmts::new_val(val))
                    } else {
                        Ok(WithStmts::new_val(val).set_unsafe())
                    }
                }
            }
        }
    }

    /// Generate an integer literal corresponding to the given type, value, and base.
    pub(crate) fn convert_integer_literal(
        &self,
        ctx: ExprContext,
        expected_type_id: Option<CQualTypeId>,
        mut literal_type_id: CQualTypeId,
        value: u64,
        base: IntBase,
        is_negated: bool,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let target_type_id = expected_type_id.unwrap_or(literal_type_id);

        if let Some(expected_type_id) = expected_type_id.filter(|&expected_type_id| {
            self.type_fits_integer_literal(expected_type_id, literal_type_id, value, is_negated)
        }) {
            literal_type_id = expected_type_id;
        }

        let literal_type_kind = &self.ast_context.resolve_type(literal_type_id.ctype).kind;
        let Some(literal_integer_kind) = literal_type_kind.integer_kind() else {
            panic!("type of integer literal is not an integer type: {literal_type_kind:?}");
        };

        let literal_type_rs = self.convert_type(literal_type_id.ctype)?;
        let suffix = numeric_literal_suffix(&literal_type_rs);
        let is_suffix = suffix.is_some();

        let mut lit_str = match base {
            IntBase::Dec => format!("{value}"),
            IntBase::Hex => format!("0x{value:x}"),
            IntBase::Oct => format!("0o{value:o}"),
        };

        if let Some(suffix) = suffix {
            lit_str.push_str(&suffix);
        }

        let mut expr = mk().lit_expr(mk().float_unsuffixed_lit(&lit_str));

        // Put the negation operator inside the cast. This will create an expression like
        // `-1 as type` without parentheses, rather than `-(1 as type)`.
        if is_negated && literal_integer_kind.is_signed() {
            expr = neg_expr(expr);
        }

        if !is_suffix && !ctx.is_pattern() {
            expr = mk().cast_expr(expr, literal_type_rs);
        }

        // We can't call `wrapping_neg` on a bare literal like `1.wrapping_neg() as type`, because
        // numeric literals have an ambiguous type. So we must put it outside the cast:
        // `(1 as type).wrapping_neg()`.
        if is_negated && !literal_integer_kind.is_signed() {
            expr = wrapping_neg_expr(expr);
        }

        // Finally, if the chosen literal type differs from the expected type, cast it now.
        self.make_cast(ctx, literal_type_id, target_type_id, expr.into())
    }

    /// Returns whether `target_type_id` is compatible with an integer literal of the provided
    /// type, value and negation.
    fn type_fits_integer_literal(
        &self,
        target_type_id: CQualTypeId,
        literal_type_id: CQualTypeId,
        value: u64,
        is_negated: bool,
    ) -> bool {
        let literal_type_kind = &self.ast_context.resolve_type(literal_type_id.ctype).kind;
        let Some(literal_integer_kind) = literal_type_kind.integer_kind() else {
            panic!("type of integer literal is not an integer type: {literal_type_kind:?}");
        };

        let target_type_kind = &self.ast_context.resolve_type(target_type_id.ctype).kind;

        target_type_kind
            .integer_kind()
            .is_some_and(|target_integer_kind| {
                // If the value is guaranteed to be in range of the target type,
                // or the target type has replaced the original literal type.
                literal_integer_kind == target_integer_kind
                    || target_integer_kind.is_guaranteed_in_range(value, is_negated)
                    || self
                        .ast_context
                        .type_kind_has_replaced(target_type_kind, literal_type_kind)
            })
    }

    pub(crate) fn convert_floating_literal(
        &self,
        ctx: ExprContext,
        expected_type_id: Option<CQualTypeId>,
        mut literal_type_id: CQualTypeId,
        value: f64,
        string: &str,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let string: Cow<_> = if string.is_empty() {
            let mut buffer = dtoa::Buffer::new();
            Cow::Owned(buffer.format(value).to_string())
        } else {
            Cow::Borrowed(string)
        };

        let target_type_id = expected_type_id.unwrap_or(literal_type_id);

        if let Some(expected_type_id) = expected_type_id.filter(|&expected_type_id| {
            self.type_fits_floating_literal(expected_type_id, literal_type_id, value)
        }) {
            literal_type_id = expected_type_id;
        }

        let literal_type_kind = &self.ast_context.resolve_type(literal_type_id.ctype).kind;
        let Some(literal_floating_kind) = literal_type_kind.floating_kind() else {
            panic!("type of floating literal is not a floating type: {literal_type_kind:?}");
        };

        // Rust only has `f32` and `f64` literals, so any other kinds must be translated as one of
        // those two, and then cast.
        let val = match literal_floating_kind {
            CFloatingKind::Float => mk().lit_expr(mk().float_lit(&string, "f32")),

            CFloatingKind::Double => mk().lit_expr(mk().float_lit(&string, "f64")),

            CFloatingKind::LongDouble | CFloatingKind::Float128 => {
                literal_type_id.ctype = self.ast_context.type_for_kind(&CTypeKind::Double);
                mk().lit_expr(mk().float_unsuffixed_lit(&string))
            }

            ref k => panic!("Unsupported floating point literal type {:?}", k),
        };

        self.make_cast(ctx, literal_type_id, target_type_id, val.into())
    }

    /// Returns whether `target_type_id` is compatible with a floating literal of the provided type
    /// and value.
    fn type_fits_floating_literal(
        &self,
        target_type_id: CQualTypeId,
        literal_type_id: CQualTypeId,
        value: f64,
    ) -> bool {
        let literal_type_kind = &self.ast_context.resolve_type(literal_type_id.ctype).kind;
        let Some(literal_floating_kind) = literal_type_kind.floating_kind() else {
            panic!("type of floating literal is not a floating type: {literal_type_kind:?}");
        };

        let target_type_kind = &self.ast_context.resolve_type(target_type_id.ctype).kind;

        target_type_kind
            .floating_kind()
            .is_some_and(|target_floating_kind| {
                literal_floating_kind == target_floating_kind
                    || target_floating_kind.is_guaranteed_in_range(value)
            })
    }

    /// Returns the bytes of a string literal, including any additional zero bytes to pad the
    /// literal to the expected size.
    pub fn string_literal_bytes(&self, ctype: CTypeId, bytes: &[u8], element_size: u8) -> Vec<u8> {
        let size = self.ast_context.array_len(ctype) * element_size as usize;
        let mut bytes_padded = Vec::with_capacity(size);
        bytes_padded.extend(bytes);
        bytes_padded.resize(size, 0);
        bytes_padded
    }

    /// Convert a C compound literal expression to a Rust expression.
    pub fn convert_compound_literal(
        &self,
        ctx: ExprContext,
        qty: CQualTypeId,
        val: CExprId,
        override_ty: Option<CQualTypeId>,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        if !qty.qualifiers.is_const && ctx.converting_macro().is_some() {
            return Err("mutable lvalues are not supported inside macros".into());
        }

        // C compound literals are lvalues, but equivalent Rust expressions generally are not.
        // So if an address is needed, store it in an intermediate variable first.
        if !ctx.is_address_needed() || !ctx.is_used() {
            return self.convert_expr(ctx.not_address_needed(), val, override_ty);
        }

        let fresh_name = self
            .renamer
            .borrow_mut()
            .pick_name("c2rust_lvalue", Namespaces::values());
        let fresh_ty = self.convert_type(override_ty.unwrap_or(qty).ctype)?;

        // Translate the expression to be assigned to the fresh variable.
        // It will be assigned by value, so we don't need its address anymore.
        let val = self.convert_expr(ctx.used().not_address_needed(), val, override_ty)?;

        // If we are translating a static variable,
        // then the fresh variable should also be static.
        if ctx.is_static() {
            Ok(val.wrap_unsafe().and_then(|val| {
                let item = mk().mutbl().static_item(&fresh_name, fresh_ty, val);
                let fresh_stmt = mk().item_stmt(item);

                WithStmts::new(vec![fresh_stmt], mk().ident_expr(fresh_name))
                    // Accessing a static variable is unsafe.
                    // In the current nightly, this applies also to taking a raw pointer,
                    // but this requirement was removed in later versions of the
                    // `raw_ref_op` feature.
                    .merge_unsafe(self.tcfg.edition < Edition2024)
            }))
        } else {
            Ok(val.and_then(|val| {
                let local = mk().local(
                    mk().set_mutbl(qty.mutability()).ident_pat(&fresh_name),
                    Some(fresh_ty),
                    Some(val),
                );
                let fresh_stmt = mk().local_stmt(Box::new(local));
                WithStmts::new(vec![fresh_stmt], mk().ident_expr(fresh_name))
            }))
        }
    }

    /// Convert an initialization list into an expression. These initialization lists can be
    /// used as array literals, struct literals, and union literals in code.
    pub fn convert_init_list(
        &self,
        ctx: ExprContext,
        expected_type_id: Option<CQualTypeId>,
        result_type_id: CQualTypeId,
        ids: &[CExprId],
        opt_union_field_id: Option<CFieldId>,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let result_type_id = expected_type_id.unwrap_or(result_type_id);

        match self.ast_context.resolve_type(result_type_id.ctype).kind {
            CTypeKind::ConstantArray(element_type_id, n) => {
                // Convert all of the provided initializer values

                let to_array_element = |id: CExprId| -> TranslationResult<_> {
                    let val =
                        self.convert_expr(ctx, id, Some(CQualTypeId::new(element_type_id)))?;
                    val.try_map(|mut val| {
                        // Array literals require all of their elements to be
                        // the correct type; they will not use implicit casts to
                        // change mut to const. This becomes a problem when an
                        // array literal is used in a position where there is no
                        // type information available to force its type to the
                        // correct const or mut variation. To avoid this issue
                        // we manually insert the otherwise elided casts in this
                        // particular context.
                        if let CExprKind::ImplicitCast(target_type_id, expr_id, _, _, _) =
                            self.ast_context.index_unwrap_parens(id).kind
                        {
                            let expr_kind = &self.ast_context[expr_id].kind;
                            let source_type_id = expr_kind
                                .get_qual_type()
                                .ok_or_else(|| format_err!("Invalid expression type"))?;

                            if self.ast_context.is_mut_to_const_pointer_cast(
                                source_type_id.ctype,
                                target_type_id.ctype,
                            ) {
                                let t = self.convert_type(target_type_id.ctype)?;
                                val = mk().cast_expr(val, t);
                            }
                        }

                        Ok(val)
                    })
                };

                // We need to handle the 4 cases in `str_init.c` with identical initializers:
                // * `ptr_extra_braces`
                // * `array_extra_braces`
                // * `array_of_ptrs`
                // * `array_of_arrays`
                // All 4 have different types, but the same initializer,
                // which is possible because C allows extra braces around any initializer element.
                // For non-string literal elements, the clang AST already fixes this up,
                // but doesn't for string literals, so we need to handle them specially.
                // The existing logic below this special case handles all except `array_extra_braces`.
                // `array_extra_braces` is uniquely identified by:
                // * there being only one element in the initializer list
                // * the element type of the array being `CTypeKind::Char` (w/o this, `array_of_arrays` is included)
                // * the expr kind being a string literal (`CExprKind::Literal` of a `CLiteral::String`).
                let is_string_literal = |id: CExprId| {
                    let ty_kind = &self.ast_context.resolve_type(element_type_id).kind;
                    let id = self.ast_context.unwrap_constant_expr(id);
                    let expr_kind = &self.ast_context.index_unwrap_parens(id).kind;
                    let is_char_array = matches!(*ty_kind, CTypeKind::Char);
                    let is_str_literal =
                        matches!(*expr_kind, CExprKind::Literal(_, CLiteral::String { .. }));
                    is_char_array && is_str_literal
                };

                let is_zero_literal = |id: CExprId| {
                    let id = self.ast_context.unwrap_constant_expr(id);
                    matches!(
                        self.ast_context.index_unwrap_parens(id).kind,
                        CExprKind::Literal(_, CLiteral::Integer(0, _base))
                    )
                };

                match ids {
                    [] => {
                        // This was likely a C array of the form `int x[16] = {}`.
                        // We'll emit that as [0; 16].
                        let len = mk().lit_expr(mk().int_unsuffixed_lit(n as u128));
                        let zeroed = self.implicit_default_expr(ctx, element_type_id)?;
                        Ok(zeroed.map(|default_value| mk().repeat_expr(default_value, len)))
                    }
                    &[single] if is_string_literal(single) => {
                        // See comment on `is_string_literal`.
                        // This detects these cases from `str_init.c`:
                        // * `ptr_extra_braces`
                        // * `array_of_ptrs`
                        // * `array_of_arrays`
                        self.convert_expr(ctx, single, expected_type_id)
                    }
                    &[single] if is_zero_literal(single) && n > 1 => {
                        // This was likely a C array of the form `int x[16] = { 0 }`.
                        // We'll emit that as [0; 16].
                        let len = mk().lit_expr(mk().int_unsuffixed_lit(n as u128));
                        Ok(to_array_element(single)?
                            .map(|default_value| mk().repeat_expr(default_value, len)))
                    }
                    [..] => {
                        Ok(ids
                            .iter()
                            .copied()
                            .map(to_array_element)
                            .chain(
                                // Pad out the array literal with default values to the desired size
                                iter::repeat(self.implicit_default_expr(ctx, element_type_id))
                                    .take(n - ids.len()),
                            )
                            .collect::<TranslationResult<WithStmts<_>>>()?
                            .map(|vals| mk().array_expr(vals)))
                    }
                }
            }
            CTypeKind::Struct(struct_id) => {
                self.convert_struct_literal(ctx, struct_id, ids.as_ref())
            }
            CTypeKind::Union(..) => self.convert_union_literal(
                ctx,
                expected_type_id,
                result_type_id,
                opt_union_field_id.expect("union field ID"),
                ids.first().copied(),
            ),
            CTypeKind::Vector(CQualTypeId { ctype, .. }, len) => {
                self.vector_list_initializer(ctx, ids, ctype, len)
            }
            ref kind if kind.is_scalar() => {
                if let Some(&first) = ids.first() {
                    self.convert_expr(ctx, first, expected_type_id)
                } else {
                    self.implicit_default_expr(ctx, result_type_id.ctype)
                }
            }
            ref t => Err(format_err!("Init list not implemented for {:?}", t).into()),
        }
    }
}

fn numeric_literal_suffix(ty: &Type) -> Option<String> {
    let Type::Path(TypePath {
        path: Path { segments, .. },
        ..
    }) = ty
    else {
        return None;
    };

    if segments.len() != 1 {
        return None;
    }

    let segment = &segments[0];

    if !segment.arguments.is_none() {
        return None;
    }

    let name = segment.ident.to_string();

    matches!(
        name.as_str(),
        "i8" | "i16"
            | "i32"
            | "i64"
            | "i128"
            | "isize"
            | "u8"
            | "u16"
            | "u32"
            | "u64"
            | "u128"
            | "usize"
    )
    .then_some(name)
}
