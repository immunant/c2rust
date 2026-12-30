#![deny(missing_docs)]
//! Implementations of clang's builtin functions

use super::*;

use crate::format_translation_err;
use crate::translator::atomics::{CAtomicBinOp, order_ty_name};
use crate::translator::simd::simd_fn_from_builtin_fn;
use c2rust_rust_tools::RustEdition::Edition2024;
use log::warn;
use std::sync::atomic::Ordering::Acquire;
use std::sync::atomic::Ordering::Relaxed;
use std::sync::atomic::Ordering::Release;
use std::sync::atomic::Ordering::SeqCst;

/// The argument type for a libc builtin function
#[derive(Copy, Clone, PartialEq)]
enum LibcFnArgType {
    /// char* or void*
    Mem,
    /// size_t
    Size,
    /// int or char
    Int,
}

impl<'c> Translation<'c> {
    /// Convert a call to a rotate builtin.
    fn convert_builtin_rotate(
        &self,
        ctx: ExprContext,
        args: &[CExprId],
        rotate_method_name: &'static str,
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        // Emit `arg0.{method_name}(arg1)`
        let arg0 = self.convert_expr(ctx, args[0], None)?;
        let arg1 = self.convert_expr(ctx, args[1], None)?;
        Ok(arg0.zip(arg1).and_then(|(arg0, arg1)| {
            let arg1 = mk().cast_expr(arg1, mk().path_ty(vec!["u32"]));
            let method_call_expr = mk().method_call_expr(arg0, rotate_method_name, vec![arg1]);
            WithStmts::new_val(method_call_expr)
        }))
    }

    /// Convert a call to a builtin function to a Rust expression
    pub fn convert_builtin(
        &self,
        ctx: ExprContext,
        expected_type_id: Option<CQualTypeId>,
        result_type_id: CQualTypeId,
        fexp: CExprId,
        args: &[CExprId],
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let expr = &self.ast_context.index_unwrap_parens(fexp);
        let src_loc = &expr.loc;
        let decl_id = match expr.kind {
            CExprKind::DeclRef(_, decl_id, _) => decl_id,
            _ => {
                return Err(TranslationError::generic(
                    "Expected declref when processing builtin",
                ));
            }
        };

        let builtin_name: &str = match self.ast_context[decl_id].kind {
            CDeclKind::Function { ref name, .. } => name,
            _ => {
                return Err(TranslationError::generic(
                    "Expected function when processing builtin",
                ));
            }
        };

        let mut source_type_id = result_type_id;
        let target_type_id = expected_type_id.unwrap_or(result_type_id);
        let val = match builtin_name {
            "__builtin_huge_valf" => {
                WithStmts::new_val(mk().abs_path_expr(vec!["core", "f32", "INFINITY"]))
            }
            "__builtin_huge_val" => {
                WithStmts::new_val(mk().abs_path_expr(vec!["core", "f64", "INFINITY"]))
            }
            "__builtin_huge_vall" => {
                self.use_crate(ExternCrate::F128);

                WithStmts::new_val(mk().abs_path_expr(vec!["f128", "f128", "INFINITY"]))
            }
            "__builtin_inff" => {
                WithStmts::new_val(mk().abs_path_expr(vec!["core", "f32", "INFINITY"]))
            }
            "__builtin_inf" => {
                WithStmts::new_val(mk().abs_path_expr(vec!["core", "f64", "INFINITY"]))
            }
            "__builtin_infl" => {
                self.use_crate(ExternCrate::F128);

                WithStmts::new_val(mk().abs_path_expr(vec!["f128", "f128", "INFINITY"]))
            }
            "__builtin_nanf" => WithStmts::new_val(mk().abs_path_expr(vec!["core", "f32", "NAN"])),
            "__builtin_nan" => WithStmts::new_val(mk().abs_path_expr(vec!["core", "f64", "NAN"])),
            "__builtin_nanl" => {
                self.use_crate(ExternCrate::F128);

                WithStmts::new_val(mk().abs_path_expr(vec!["f128", "f128", "NAN"]))
            }
            "__builtin_signbit" | "__builtin_signbitf" | "__builtin_signbitl" => {
                self.import_num_traits(args[0])?;

                let val = self.convert_expr(ctx, args[0], None)?;
                source_type_id.ctype = self.ast_context.type_for_kind(&CTypeKind::Bool);

                val.map(|v| mk().method_call_expr(v, "is_sign_negative", vec![]))
            }
            "__builtin_ffs" | "__builtin_ffsl" | "__builtin_ffsll" => {
                let val = self.convert_expr(ctx, args[0], None)?;
                source_type_id.ctype = self.ast_context.type_for_kind(&CTypeKind::UInt32);

                val.map(|x| {
                    let add = BinOp::Add(Default::default());
                    let zero = mk().lit_expr(mk().int_lit(0, ""));
                    let one = mk().lit_expr(mk().int_lit(1, ""));
                    let cmp = BinOp::Eq(Default::default());
                    let zeros = mk().method_call_expr(x.clone(), "trailing_zeros", vec![]);
                    let zeros_plus1 = mk().binary_expr(add, zeros, one);
                    let block = mk().block(vec![mk().expr_stmt(zero.clone())]);
                    let cond = mk().binary_expr(cmp, x, zero);

                    mk().ifte_expr(cond, block, Some(zeros_plus1))
                })
            }
            "__builtin_clz" | "__builtin_clzl" | "__builtin_clzll" => {
                let val = self.convert_expr(ctx, args[0], None)?;
                source_type_id.ctype = self.ast_context.type_for_kind(&CTypeKind::UInt32);

                val.map(|x| mk().method_call_expr(x, "leading_zeros", vec![]))
            }
            "__builtin_ctz" | "__builtin_ctzl" | "__builtin_ctzll" => {
                let val = self.convert_expr(ctx, args[0], None)?;
                source_type_id.ctype = self.ast_context.type_for_kind(&CTypeKind::UInt32);

                val.map(|x| mk().method_call_expr(x, "trailing_zeros", vec![]))
            }
            "__builtin_bswap16" | "__builtin_bswap32" | "__builtin_bswap64" => {
                let val = self.convert_expr(ctx, args[0], None)?;
                val.map(|x| mk().method_call_expr(x, "swap_bytes", vec![]))
            }
            "__builtin_fabs" | "__builtin_fabsf" | "__builtin_fabsl" => {
                self.import_num_traits(args[0])?;

                let val = self.convert_expr(ctx, args[0], None)?;
                val.map(|x| mk().method_call_expr(x, "abs", vec![]))
            }
            "__builtin_isfinite" | "__builtin_isnan" => {
                self.import_num_traits(args[0])?;

                let val = self.convert_expr(ctx, args[0], None)?;

                let seg = match builtin_name {
                    "__builtin_isfinite" => "is_finite",
                    "__builtin_isnan" => "is_nan",
                    _ => panic!(),
                };
                source_type_id.ctype = self.ast_context.type_for_kind(&CTypeKind::Bool);

                val.map(|x| mk().method_call_expr(x, seg, vec![]))
            }
            "__builtin_isinf_sign" => {
                let zero = self.convert_integer_literal(
                    ctx.used(),
                    None,
                    target_type_id,
                    0,
                    IntBase::Dec,
                    false,
                )?;
                let one = self.convert_integer_literal(
                    ctx.used(),
                    None,
                    target_type_id,
                    1,
                    IntBase::Dec,
                    false,
                )?;
                let minus_one = self.convert_integer_literal(
                    ctx.used(),
                    None,
                    target_type_id,
                    1,
                    IntBase::Dec,
                    true,
                )?;
                self.import_num_traits(args[0])?;
                source_type_id = target_type_id;

                // isinf_sign(x) -> fabs(x) == infinity ? (signbit(x) ? -1 : 1) : 0
                let val = self.convert_expr(ctx, args[0], None)?;
                val.zip(zero)
                    .zip(one)
                    .zip(minus_one)
                    .map(|(((val, zero), one), minus_one)| {
                        let inner_cond =
                            mk().method_call_expr(val.clone(), "is_sign_positive", vec![]);
                        let one_block = mk().block(vec![mk().expr_stmt(one)]);
                        let inner_ifte = mk().ifte_expr(inner_cond, one_block, Some(minus_one));
                        let outer_cond = mk().method_call_expr(val, "is_infinite", vec![]);
                        let inner_ifte_block = mk().block(vec![mk().expr_stmt(inner_ifte)]);
                        mk().ifte_expr(outer_cond, inner_ifte_block, Some(zero))
                    })
            }
            "__builtin_flt_rounds" => {
                // LLVM simply lowers this to the constant one which means
                // that floats are rounded to the nearest number.
                // https://github.com/llvm-mirror/llvm/blob/master/lib/CodeGen/IntrinsicLowering.cpp#L470
                source_type_id = target_type_id;
                self.convert_integer_literal(ctx, None, target_type_id, 1, IntBase::Dec, false)?
            }
            "__builtin_expect" => self.convert_expr(ctx, args[0], None)?,

            "__builtin_popcount" | "__builtin_popcountl" | "__builtin_popcountll" => {
                let val = self.convert_expr(ctx, args[0], None)?;
                source_type_id.ctype = self.ast_context.type_for_kind(&CTypeKind::UInt32);

                val.map(|x| mk().method_call_expr(x, "count_ones", vec![]))
            }
            "__builtin_bzero" => {
                let ptr_stmts = self.convert_expr(ctx.used(), args[0], None)?;
                let n_stmts = self.convert_expr(ctx.used(), args[1], None)?;
                let write_bytes = mk().abs_path_expr(vec!["core", "ptr", "write_bytes"]);
                let zero = mk().lit_expr(mk().int_lit(0, "u8"));
                let call = ptr_stmts.and_then(|ptr| {
                    n_stmts.map(|n| mk().call_expr(write_bytes, vec![ptr, zero, n]))
                });
                self.convert_side_effects_expr(
                    ctx,
                    call,
                    "__builtin_bzero value is not supposed to be used",
                )
            }

            // If the target does not support data prefetch, the address expression is evaluated if
            // it includes side effects but no other code is generated and GCC does not issue a warning.
            // void __builtin_prefetch (const void *addr, ...);
            "__builtin_prefetch" => self.convert_expr(ctx.unused(), args[0], None)?,

            "__builtin_memcpy" | "__builtin_memcmp" | "__builtin_memmove" | "__builtin_strncmp"
            | "__builtin_strncpy" | "__builtin_strncat" => {
                self.convert_libc_fns(builtin_name, ctx, args, &[
                    LibcFnArgType::Mem,
                    LibcFnArgType::Mem,
                    LibcFnArgType::Size,
                ])?
            }
            "__builtin_memchr" | "__builtin_memset" => {
                self.convert_libc_fns(builtin_name, ctx, args, &[
                    LibcFnArgType::Mem,
                    LibcFnArgType::Int,
                    LibcFnArgType::Size,
                ])?
            }
            "__builtin_strchr" | "__builtin_strrchr" => {
                self.convert_libc_fns(builtin_name, ctx, args, &[
                    LibcFnArgType::Mem,
                    LibcFnArgType::Int,
                ])?
            }
            "__builtin_strndup" | "__builtin_strnlen" => {
                self.convert_libc_fns(builtin_name, ctx, args, &[
                    LibcFnArgType::Mem,
                    LibcFnArgType::Size,
                ])?
            }
            "__builtin_strdup" | "__builtin_strlen" => {
                self.convert_libc_fns(builtin_name, ctx, args, &[LibcFnArgType::Mem])?
            }
            "__builtin_strcmp" | "__builtin_strcat" | "__builtin_strcpy" | "__builtin_strcspn"
            | "__builtin_strpbrk" | "__builtin_strspn" | "__builtin_strstr" => self
                .convert_libc_fns(builtin_name, ctx, args, &[
                    LibcFnArgType::Mem,
                    LibcFnArgType::Mem,
                ])?,

            "__builtin_add_overflow"
            | "__builtin_sadd_overflow"
            | "__builtin_saddl_overflow"
            | "__builtin_saddll_overflow"
            | "__builtin_uadd_overflow"
            | "__builtin_uaddl_overflow"
            | "__builtin_uaddll_overflow" => {
                self.convert_overflow_arith(ctx, "overflowing_add", args)?
            }

            "__builtin_sub_overflow"
            | "__builtin_ssub_overflow"
            | "__builtin_ssubl_overflow"
            | "__builtin_ssubll_overflow"
            | "__builtin_usub_overflow"
            | "__builtin_usubl_overflow"
            | "__builtin_usubll_overflow" => {
                self.convert_overflow_arith(ctx, "overflowing_sub", args)?
            }

            "__builtin_mul_overflow"
            | "__builtin_smul_overflow"
            | "__builtin_smull_overflow"
            | "__builtin_smulll_overflow"
            | "__builtin_umul_overflow"
            | "__builtin_umull_overflow"
            | "__builtin_umulll_overflow" => {
                self.convert_overflow_arith(ctx, "overflowing_mul", args)?
            }

            // Should be safe to always return 0 here.  "A return of 0 does not indicate that the
            // value is *not* a constant, but merely that GCC cannot prove it is a constant with
            // the specified value of the -O option. "
            "__builtin_constant_p" => {
                source_type_id = target_type_id;
                self.convert_integer_literal(ctx, None, target_type_id, 0, IntBase::Dec, false)?
            }

            "__builtin_object_size" => {
                // We can't convert this to Rust, but it should be safe to always return -1/0
                // (depending on the value of `type`), so we emit the following:
                //
                // ```
                // (if (type & 2) == 0 {
                //     -1 as ...
                // } else {
                //     0 as ...
                // })
                // ```
                let ptr_arg = self.convert_expr(ctx, args[0], None)?;
                let type_arg = self.convert_expr(ctx, args[1], None)?;

                let result_type_rs = self.convert_type(result_type_id.ctype)?;
                let minus_one = mk().cast_expr(
                    neg_expr(mk().lit_expr(mk().int_lit(1, "isize"))),
                    result_type_rs,
                );
                let zero = self.convert_integer_literal(
                    ctx.used(),
                    None,
                    result_type_id,
                    0,
                    IntBase::Dec,
                    false,
                )?;

                ptr_arg
                    .zip(type_arg)
                    .zip(zero)
                    .map(|((_ptr_arg, type_arg), zero)| {
                        let type_and_2 = mk().binary_expr(
                            BinOp::BitAnd(Default::default()),
                            type_arg,
                            mk().lit_expr(mk().int_lit(2, "")),
                        );
                        let if_cond = mk().binary_expr(
                            BinOp::Eq(Default::default()),
                            type_and_2,
                            mk().lit_expr(mk().int_lit(0, "")),
                        );
                        mk().ifte_expr(
                            if_cond,
                            mk().block(vec![mk().expr_stmt(minus_one)]),
                            Some(zero),
                        )
                    })
            }

            "__builtin_va_start" => {
                if ctx.is_used()
                    || args.len() != 2
                    || self
                        .match_vastart(args[0])
                        .map_or(true, |va_id| self.ast_context.get_decl(&va_id).is_none())
                {
                    return Err(TranslationError::generic("Unsupported va_start"));
                }

                let dst = self.convert_expr(ctx.used(), args[0], None)?;
                let fn_ctx = self.function_context.borrow();
                let src = fn_ctx.get_va_list_arg_name();

                let call_expr = mk().method_call_expr(mk().ident_expr(src), "clone", vec![]);
                let assign_expr = mk().assign_expr(dst.to_expr(), call_expr);
                let stmt = mk().semi_stmt(assign_expr);

                WithStmts::new(vec![stmt], self.panic_or_err("va_start stub"))
            }
            "__builtin_va_copy" => {
                if ctx.is_used() || args.len() != 2 || self.match_vacopy(args[0], args[1]).is_none()
                {
                    return Err(TranslationError::generic("Unsupported va_copy"));
                }

                let dst = self.convert_expr(ctx.used(), args[0], None)?;
                let src = self.convert_expr(ctx.used(), args[1], None)?;

                let call_expr = mk().method_call_expr(src.to_expr(), "clone", vec![]);
                let assign_expr = mk().assign_expr(dst.to_expr(), call_expr);
                let stmt = mk().semi_stmt(assign_expr);

                WithStmts::new(vec![stmt], self.panic_or_err("va_copy stub"))
            }
            "__builtin_va_end" => {
                if ctx.is_used() || args.len() != 1 || self.match_vaend(args[0]).is_none() {
                    return Err(TranslationError::generic("Unsupported va_end"));
                }

                // nothing to do since the translated Rust `va_list` values get `Drop`'ed.
                WithStmts::new_val(self.panic("va_end stub"))
            }

            "__builtin_alloca" => {
                let count = self.convert_expr(ctx.used(), args[0], None)?;

                // Get `alloca` allocation storage.
                let mut fn_ctx = self.function_context.borrow_mut();
                let alloca_allocations_name =
                    &*fn_ctx.alloca_allocations_name.get_or_insert_with(|| {
                        self.renamer
                            .borrow_mut()
                            .pick_name("c2rust_alloca_allocations", Namespaces::values())
                    });

                // c2rust_alloca_allocations.last_mut().unwrap().as_mut_ptr()
                let mut expr = mk().method_chain_expr(
                    mk().ident_expr(alloca_allocations_name.as_str()),
                    vec![
                        (mk().path_segment("last_mut"), vec![]),
                        (mk().path_segment("unwrap"), vec![]),
                        (mk().path_segment("as_mut_ptr"), vec![]),
                    ],
                );

                source_type_id = target_type_id;
                let target_type_kind = &self.ast_context.resolve_type(target_type_id.ctype).kind;
                let needs_cast = match target_type_kind {
                    &CTypeKind::Pointer(pointee_type_id) => {
                        let pointee_type_kind =
                            &self.ast_context.resolve_type(pointee_type_id.ctype).kind;
                        !matches!(pointee_type_kind, CTypeKind::UInt8)
                    }
                    _ => true,
                };

                if needs_cast {
                    let target_type_rs = self.convert_type(target_type_id.ctype)?;
                    expr = mk().cast_expr(expr, target_type_rs);
                }

                count.and_then(|count| {
                    // c2rust_alloca_allocations.push(std::vec::from_elem(0, count));
                    let init_expr = vec_expr(
                        mk().lit_expr(mk().int_unsuffixed_lit(0)),
                        cast_int(count, "usize", false),
                    );
                    let push_stmt = mk().semi_stmt(mk().method_call_expr(
                        mk().ident_expr(alloca_allocations_name),
                        "push",
                        vec![init_expr],
                    ));
                    WithStmts::new(vec![push_stmt], expr)
                })
            }

            "__builtin_return_address" | "__builtin_frame_address" => {
                // GCC's `__builtin_return_address` and `__builtin_frame_address`
                // have no Rust equivalent: Rust does not surface LLVM's
                // `@llvm.returnaddress` / `@llvm.frameaddress` intrinsics, and
                // an inline-asm implementation would depend on frame-pointer
                // codegen we don't control. Translating to a null pointer keeps
                // the output compilable; consumers using the value for debug
                // logging will see null instead of a meaningful address.
                if let Some(loc) = self.ast_context.display_loc(src_loc) {
                    warn!("{loc}: {builtin_name} has no Rust equivalent; emitting null pointer");
                } else {
                    warn!("{builtin_name} has no Rust equivalent; emitting null pointer");
                }
                let level = self.convert_expr(ctx.unused(), args[0], None)?;
                level.and_then(|_| {
                    let void_ty = mk().abs_path_ty(vec!["core", "ffi", "c_void"]);
                    let type_args = mk().angle_bracketed_args(vec![void_ty]);
                    let null_expr = mk().call_expr(
                        mk().abs_path_expr(vec![
                            mk().path_segment("core"),
                            mk().path_segment("ptr"),
                            mk().path_segment_with_args("null_mut", type_args),
                        ]),
                        vec![],
                    );
                    WithStmts::new_val(null_expr)
                })
            }

            "__builtin_extract_return_addr" | "__builtin_frob_return_addr" => {
                // GCC documents these as identity functions on most
                // architectures (only used to mask/unmask hardware-specific
                // bits like the ARM Thumb mode bit). Pass the argument
                // through unchanged.
                self.convert_expr(ctx, args[0], None)?
            }

            "__builtin_ia32_pause" => {
                let fn_name = "_mm_pause";
                self.import_simd_function(fn_name)?;
                let ident = mk().ident_expr(fn_name);
                let call = mk().call_expr(ident, vec![]);
                self.convert_side_effects_expr(
                    ctx,
                    WithStmts::new_val(call),
                    "Builtin is not supposed to be used",
                )
            }

            "__builtin_arm_yield" => {
                let fn_name = "__yield";
                if self.tcfg.edition < Edition2024 {
                    self.use_legacy_stdsimd();
                    self.use_cfg_attr(r#"version("1.78"), feature(stdarch_arm_hints)"#);
                    self.use_cfg_attr(
                        r#"all(version("1.78"), target_arch = "arm"), feature(stdarch_arm_neon_intrinsics)"#,
                    );
                } else {
                    self.use_feature("stdarch_arm_hints");
                    self.use_cfg_attr(
                        r#"target_arch = "arm", feature(stdarch_arm_neon_intrinsics)"#,
                    );
                }
                self.import_arch_function("arm", fn_name);
                self.import_arch_function("aarch64", fn_name);
                let ident = mk().ident_expr(fn_name);
                let call = mk().call_expr(ident, vec![]);
                self.convert_side_effects_expr(
                    ctx,
                    WithStmts::new_val(call),
                    "Builtin is not supposed to be used",
                )
            }

            "__sync_val_compare_and_swap_1"
            | "__sync_val_compare_and_swap_2"
            | "__sync_val_compare_and_swap_4"
            | "__sync_val_compare_and_swap_8"
            | "__sync_val_compare_and_swap_16"
            | "__sync_bool_compare_and_swap_1"
            | "__sync_bool_compare_and_swap_2"
            | "__sync_bool_compare_and_swap_4"
            | "__sync_bool_compare_and_swap_8"
            | "__sync_bool_compare_and_swap_16" => {
                let arg0 = self.convert_expr(ctx.used(), args[0], None)?;
                let arg1 = self.convert_expr(ctx.used(), args[1], None)?;
                let arg2 = self.convert_expr(ctx.used(), args[2], None)?;
                arg0.zip(arg1)
                    .zip(arg2)
                    .and_then_try(|((arg0, arg1), arg2)| {
                        let returns_val = builtin_name.starts_with("__sync_val");
                        self.convert_atomic_cxchg(
                            ctx,
                            false,
                            SeqCst,
                            SeqCst,
                            args[0],
                            arg0,
                            arg1,
                            arg2,
                            returns_val,
                        )
                    })?
            }

            "__sync_synchronize" => {
                let atomic_func = self.atomic_intrinsic_expr("fence", &[SeqCst]);
                let call_expr = mk().call_expr(atomic_func, vec![]);
                self.convert_side_effects_expr(
                    ctx,
                    WithStmts::new_val(call_expr),
                    "Builtin is not supposed to be used",
                )
            }

            // `__atomic_thread_fence` is a full fence (`atomic_fence`);
            // `__atomic_signal_fence` only fences the compiler
            // (`compiler_fence`). The order picks the intrinsic at
            // compile time, so we only support a constant one. A relaxed fence
            // is a no-op (and Rust has no relaxed fence intrinsic), so we drop it.
            "__atomic_thread_fence" | "__atomic_signal_fence" | "__c11_atomic_signal_fence" => {
                let order = self.convert_memordering(args[0]).ok_or_else(|| {
                    format_translation_err!(
                        self.ast_context.display_loc(src_loc),
                        "non-constant memory order argument to {} is not supported",
                        builtin_name
                    )
                })?;
                let call_expr = if order == Relaxed {
                    mk().tuple_expr(vec![])
                } else if builtin_name == "__atomic_thread_fence" {
                    mk().call_expr(self.atomic_intrinsic_expr("fence", &[order]), vec![])
                } else {
                    let ordering = mk().abs_path_expr(vec![
                        "core",
                        "sync",
                        "atomic",
                        "Ordering",
                        order_ty_name(order),
                    ]);
                    mk().call_expr(
                        mk().abs_path_expr(vec!["core", "sync", "atomic", "compiler_fence"]),
                        vec![ordering],
                    )
                };
                self.convert_side_effects_expr(
                    ctx,
                    WithStmts::new_val(call_expr),
                    "Builtin is not supposed to be used",
                )
            }

            "__sync_lock_test_and_set_1"
            | "__sync_lock_test_and_set_2"
            | "__sync_lock_test_and_set_4"
            | "__sync_lock_test_and_set_8"
            | "__sync_lock_test_and_set_16" => {
                // Emit `atomic_xchg_acquire(arg0, arg1)`
                let atomic_func = self.atomic_intrinsic_expr("xchg", &[Acquire]);
                let value = self.atomic_value(args[0])?;
                let arg0 = self.convert_expr(ctx.used(), args[0], None)?;
                let arg1 = self.convert_expr(ctx.used(), args[1], None)?;
                arg0.zip(arg1).and_then(|(arg0, arg1)| {
                    let call_expr = value.restore(
                        mk().call_expr(atomic_func, vec![value.storage(arg0), value.lower(arg1)]),
                    );
                    self.convert_side_effects_expr(
                        ctx,
                        WithStmts::new_val(call_expr),
                        "Builtin is not supposed to be used",
                    )
                })
            }

            "__sync_lock_release_1"
            | "__sync_lock_release_2"
            | "__sync_lock_release_4"
            | "__sync_lock_release_8"
            | "__sync_lock_release_16" => {
                // Emit `atomic_store_release(arg0, 0)`
                let atomic_func = self.atomic_intrinsic_expr("store", &[Release]);
                let value = self.atomic_value(args[0])?;
                let arg0 = self.convert_expr(ctx.used(), args[0], None)?;
                arg0.and_then(|arg0| {
                    let call_expr =
                        mk().call_expr(atomic_func, vec![value.storage(arg0), value.zero()]);
                    self.convert_side_effects_expr(
                        ctx,
                        WithStmts::new_val(call_expr),
                        "Builtin is not supposed to be used",
                    )
                })
            }
            // There's currently no way to replicate this functionality in Rust, so we just
            // pass the ptr input param in its place.
            "__builtin_assume_aligned" => self.convert_expr(ctx, args[0], None)?,
            // Skip over, there's no way to implement it in Rust
            "__builtin_unwind_init" => WithStmts::new_val(self.panic_or_err("no value")),
            "__builtin_unreachable" => WithStmts::new(
                vec![mk().semi_stmt(mk().mac_expr(mk().mac::<Vec<TokenTree>>(
                    mk().path(vec!["unreachable"]),
                    vec![],
                    MacroDelimiter::Paren(Default::default()),
                )))],
                self.panic_or_err("unreachable stub"),
            ),

            "__builtin_rotateleft8"
            | "__builtin_rotateleft16"
            | "__builtin_rotateleft32"
            | "__builtin_rotateleft64" => self.convert_builtin_rotate(ctx, args, "rotate_left")?,

            "__builtin_rotateright8"
            | "__builtin_rotateright16"
            | "__builtin_rotateright32"
            | "__builtin_rotateright64" => {
                self.convert_builtin_rotate(ctx, args, "rotate_right")?
            }

            _ => {
                if let Some(atomic_op) = CAtomicBinOp::from_sync_builtin_fn(builtin_name) {
                    let arg0 = self.convert_expr(ctx.used(), args[0], None)?;
                    let arg1 = self.convert_expr(ctx.used(), args[1], None)?;
                    let arg1_type_id = self
                        .ast_context
                        .index_unwrap_parens(args[1])
                        .kind
                        .get_qual_type()
                        .ok_or_else(|| format_err!("bad arg1 type"))?;
                    arg0.zip(arg1).and_then_try(|(arg0, arg1)| {
                        self.convert_atomic_op(ctx, atomic_op, SeqCst, arg0, arg1, arg1_type_id)
                    })?
                } else if let Some(fn_name) = simd_fn_from_builtin_fn(builtin_name) {
                    self.convert_simd_builtin(ctx, fn_name, args)?
                } else {
                    return Err(format_translation_err!(
                        self.ast_context.display_loc(src_loc),
                        "Unimplemented builtin {}",
                        builtin_name
                    ));
                }
            }
        };

        self.make_cast(ctx, source_type_id, target_type_id, val)
    }

    fn import_num_traits(&self, arg_id: CExprId) -> TranslationResult<()> {
        let arg_type_id = self
            .ast_context
            .index_unwrap_parens(arg_id)
            .kind
            .get_qual_type()
            .ok_or_else(|| format_err!("bad arg type"))?;
        let arg_type_kind = &self.ast_context.resolve_type(arg_type_id.ctype).kind;

        match arg_type_kind {
            CTypeKind::LongDouble | CTypeKind::Float128 => {
                self.use_crate(ExternCrate::NumTraits);
                self.with_cur_file_item_store(|item_store| {
                    item_store.add_use(true, vec!["num_traits".into()], "Float");
                });
            }
            _ => {}
        }

        Ok(())
    }

    // This translation logic handles converting code that uses
    // https://gcc.gnu.org/onlinedocs/gcc/Integer-Overflow-Builtins.html
    fn convert_overflow_arith(
        &self,
        ctx: ExprContext,
        method_name: &str,
        args: &[CExprId],
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let &[a_arg, b_arg, out_arg] = args else {
            return Err(TranslationError::generic(
                "`convert_overflow_arith` must have exactly 3 arguments",
            ));
        };

        let arg_type = |arg: CExprId| {
            self.ast_context
                .index_unwrap_parens(arg)
                .kind
                .get_type()
                .ok_or_else(|| TranslationError::generic("overflow builtin argument has no type"))
        };
        let result_ty_id = self
            .ast_context
            .get_pointee_qual_type(arg_type(out_arg)?)
            .ok_or_else(|| TranslationError::generic("overflow builtin output is not a pointer"))?
            .ctype;
        let type_kind = |ty| &self.ast_context.resolve_type(ty).kind;
        let a_kind = type_kind(arg_type(a_arg)?);
        let b_kind = type_kind(arg_type(b_arg)?);
        let result_kind = type_kind(result_ty_id);

        // The `s`/`u`-prefixed builtins use one common type; the type-generic
        // ones accept operand and result types that all differ. With a common
        // type, Rust's native `overflowing_*` matches the builtin exactly.
        // Otherwise, overflow is defined against the infinite-precision result,
        // so compute in `i128` and check that narrowing to the result type
        // preserves the value.
        let same_types = a_kind == b_kind && b_kind == result_kind;
        let is_128_bit = |kind: &CTypeKind| matches!(kind, CTypeKind::Int128 | CTypeKind::UInt128);
        if !same_types && [a_kind, b_kind, result_kind].into_iter().any(is_128_bit) {
            // The `i128` computation below cannot represent all values of
            // `unsigned __int128` operands or results. Reject rather than
            // translate wrongly: https://github.com/immunant/c2rust/issues/1878
            return Err(TranslationError::generic(
                "mixed-type overflow builtins involving 128-bit integers are not supported",
            ));
        }
        let result_ty = if same_types {
            None
        } else {
            Some(self.convert_type(result_ty_id)?)
        };

        let args = self.convert_exprs(ctx.used(), args, None)?;
        args.and_then_try(|args| {
            let [a, b, out]: [_; 3] = args.try_into().map_err(|_| "expected 3 arguments")?;
            let (a, b) = if same_types {
                (a, b)
            } else {
                (cast_int(a, "i128", true), cast_int(b, "i128", true))
            };
            let overflowing = mk().method_call_expr(a, method_name, vec![b]);
            let result_name = self
                .renamer
                .borrow_mut()
                .pick_name("c2rust_result", Namespaces::values());
            let over_name = self
                .renamer
                .borrow_mut()
                .pick_name("c2rust_overflowed", Namespaces::values());
            let mut stmts = vec![mk().local_stmt(Box::new(mk().local(
                mk().tuple_pat(vec![
                    mk().ident_pat(&result_name),
                    mk().ident_pat(&over_name),
                ]),
                None,
                Some(overflowing),
            )))];
            let mut overflowed = mk().ident_expr(&over_name);
            let mut out_name = result_name.clone();

            if let Some(result_ty) = result_ty {
                // `c2rust_result as result_ty` truncates silently. Casting back
                // up and comparing against `c2rust_result` detects when that
                // truncation lost information -- overflow distinct from
                // `overflowing`'s own flag, which only fires when even `i128`
                // cannot hold the result.
                let narrow_name = self
                    .renamer
                    .borrow_mut()
                    .pick_name("c2rust_result_narrow", Namespaces::values());
                stmts.push(mk().local_stmt(Box::new(mk().local(
                    mk().ident_pat(&narrow_name),
                    None,
                    Some(mk().cast_expr(mk().ident_expr(&result_name), result_ty)),
                ))));
                let roundtrip =
                    mk().cast_expr(mk().ident_expr(&narrow_name), mk().path_ty(vec!["i128"]));
                let truncated = mk().binary_expr(
                    BinOp::Ne(Default::default()),
                    roundtrip,
                    mk().ident_expr(&result_name),
                );
                overflowed = mk().binary_expr(BinOp::Or(Default::default()), overflowed, truncated);
                out_name = narrow_name;
            }

            stmts.push(mk().expr_stmt(mk().assign_expr(
                mk().unary_expr(UnOp::Deref(Default::default()), out),
                mk().ident_expr(out_name),
            )));

            Ok(WithStmts::new(stmts, overflowed))
        })
    }

    /// Converts a `__builtin_{mem|str}*` use by calling the equivalent libc fn.
    fn convert_libc_fns(
        &self,
        builtin_name: &str,
        ctx: ExprContext,
        args: &[CExprId],
        arg_types: &[LibcFnArgType],
    ) -> TranslationResult<WithStmts<Box<Expr>>> {
        let name = &builtin_name[10..];
        self.use_crate(ExternCrate::Libc);
        let mem = mk().abs_path_expr(vec!["libc", name]);
        let args = self.convert_exprs(ctx.used(), args, None)?;
        args.and_then_try(|args| {
            if args.len() != arg_types.len() {
                // This should not generally happen, as the C frontend checks these first
                Err(err_msg(format!(
                    "wrong number of arguments for {}: expected {}, found {}",
                    builtin_name,
                    arg_types.len(),
                    args.len()
                ))
                .context(TranslationErrorKind::Generic))?
            }
            let args_casted = args
                .into_iter()
                .zip(arg_types)
                .map(|(arg, &ty)| {
                    if ty == LibcFnArgType::Size {
                        self.use_crate(ExternCrate::Libc);
                        mk().cast_expr(arg, mk().abs_path_ty(vec!["libc", "size_t"]))
                    } else {
                        arg
                    }
                })
                .collect::<Vec<_>>();
            let mem_expr = mk().call_expr(mem, args_casted);

            Ok(self.convert_side_effects_expr(
                ctx,
                WithStmts::new_val(mem_expr),
                &format!("__builtin_{} not used", name),
            ))
        })
    }
}
