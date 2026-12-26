#![feature(rustc_private)]

use c2rust_refactor::file_io::OutputMode;
use c2rust_refactor::{lib_main, Command as RefactorCommand, Options, RustcArgSource};
use c2rust_rust_tools::rustc;
use c2rust_rust_tools::rustfmt;
use c2rust_rust_tools::sanitize_file_name;
use c2rust_rust_tools::RustEdition;
use insta::assert_snapshot;
use itertools::Itertools;
use std::path::Path;

#[must_use]
struct RefactorTest<'a> {
    command: &'a str,
    command_args: &'a [&'a str],
    path: Option<&'a str>,
    edition: RustEdition,
    old_expect_format_error: bool,
    new_expect_format_error: bool,
    old_expect_compile_error: bool,
    new_expect_compile_error: bool,
}

fn refactor(command: &str) -> RefactorTest {
    RefactorTest {
        command,
        command_args: &[],
        path: None,
        edition: Default::default(),
        old_expect_format_error: false,
        new_expect_format_error: false,
        old_expect_compile_error: false,
        new_expect_compile_error: false,
    }
}

impl<'a> RefactorTest<'a> {
    #[allow(unused)] // TODO remove, will be used soon
    pub fn command_args(self, command_args: &'a [&'a str]) -> Self {
        Self {
            command_args,
            ..self
        }
    }

    pub fn named(self, path: &'a str) -> Self {
        Self {
            path: Some(path),
            ..self
        }
    }

    #[allow(unused)] // TODO remove once `c2rust-refactor` is upgraded to edition 2024.
    pub fn edition(self, edition: RustEdition) -> Self {
        Self { edition, ..self }
    }

    pub fn old_expect_format_error(self, expect_error: bool) -> Self {
        Self {
            old_expect_format_error: expect_error,
            ..self
        }
    }

    pub fn new_expect_format_error(self, expect_error: bool) -> Self {
        Self {
            new_expect_format_error: expect_error,
            ..self
        }
    }

    pub fn expect_format_error(self, expect_error: bool) -> Self {
        self.old_expect_format_error(expect_error)
            .new_expect_format_error(expect_error)
    }

    pub fn old_expect_compile_error(self, expect_error: bool) -> Self {
        Self {
            old_expect_compile_error: expect_error,
            ..self
        }
    }

    pub fn new_expect_compile_error(self, expect_error: bool) -> Self {
        Self {
            new_expect_compile_error: expect_error,
            ..self
        }
    }

    pub fn expect_compile_error(self, expect_error: bool) -> Self {
        self.old_expect_compile_error(expect_error)
            .new_expect_compile_error(expect_error)
    }

    pub fn test(self) {
        let Self {
            command,
            path,
            command_args,
            edition,
            old_expect_format_error,
            new_expect_format_error,
            old_expect_compile_error,
            new_expect_compile_error,
        } = self;
        let path_buf;
        let path = match path {
            Some(path) => path,
            None => {
                path_buf = format!("{command}.rs");
                &path_buf
            }
        };
        test_refactor(
            command,
            command_args,
            path,
            edition,
            old_expect_format_error,
            new_expect_format_error,
            old_expect_compile_error,
            new_expect_compile_error,
        );
    }
}

/// Lets fixtures use the real `c2rust_bitfields` derive. Cargo builds the
/// dev-dependency next to this test binary; any build of it will do.
fn bitfields_args() -> Vec<String> {
    let deps = std::env::current_exe()
        .unwrap()
        .parent()
        .unwrap()
        .to_owned();
    let rlib = fs_err::read_dir(&deps)
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|path| {
            let name = path.file_name().unwrap().to_str().unwrap();
            name.starts_with("libc2rust_bitfields-") && name.ends_with(".rlib")
        })
        .max_by_key(|path| fs_err::metadata(path).unwrap().modified().unwrap())
        .expect("the c2rust-bitfields dev-dependency should be built");
    vec![
        "-L".into(),
        format!("dependency={}", deps.display()),
        "--extern".into(),
        format!("c2rust_bitfields={}", rlib.display()),
    ]
}

#[allow(clippy::too_many_arguments)]
fn test_refactor(
    command: &str,
    command_args: &[&str],
    path: &str,
    edition: RustEdition,
    old_expect_format_error: bool,
    new_expect_format_error: bool,
    old_expect_compile_error: bool,
    new_expect_compile_error: bool,
) {
    let tests_dir = Path::new("tests/snapshots");
    let old_path = tests_dir.join(path);
    let extra_args = bitfields_args();

    rustfmt(&old_path)
        .current_toolchain()
        .edition(edition)
        .check(true)
        .expect_error(old_expect_format_error)
        .run();
    rustc(&old_path)
        .current_toolchain()
        .edition(edition)
        .args(&extra_args)
        .expect_error(old_expect_compile_error)
        .run();

    let new_path = old_path.with_extension("new"); // Output from `alongside`.

    let old_path = old_path.to_str().unwrap();
    let rustc_args = [old_path, "--edition", edition.as_str()];

    lib_main(Options {
        rewrite_modes: vec![OutputMode::Alongside],
        // As on the command line, `;` separates chained commands.
        commands: [command]
            .into_iter()
            .chain(command_args.iter().copied())
            .collect::<Vec<_>>()
            .split(|&arg| arg == ";")
            .map(|command| RefactorCommand {
                name: command[0].to_owned(),
                args: command[1..].iter().map(|&arg| arg.to_owned()).collect(),
            })
            .collect(),
        rustc_args: RustcArgSource::CmdLine(
            rustc_args
                .map(|arg| arg.to_owned())
                .into_iter()
                .chain(extra_args.iter().cloned())
                .collect(),
        ),
        cursors: Default::default(),
        marks: Default::default(),
        plugins: Default::default(),
        plugin_dirs: Default::default(),
    })
    .unwrap();

    // TODO Run `rustfmt` by default as part of `c2rust-refactor`
    // with the same `--disable-rustfmt` flag that `c2rust-transpile` has.
    rustfmt(&new_path)
        .current_toolchain()
        .edition(edition)
        .expect_error(new_expect_format_error)
        .run();
    rustc(&new_path)
        .current_toolchain()
        .edition(edition)
        .args(&extra_args)
        .expect_error(new_expect_compile_error)
        .run();

    let new_rs = fs_err::read_to_string(&new_path).unwrap();

    let snapshot_parts_no_cmd;
    let snapshot_parts_with_cmd;
    let snapshot_name_parts = if Some(command) == path.strip_suffix(".rs") {
        snapshot_parts_no_cmd = ["refactor", path];
        &snapshot_parts_no_cmd[..]
    } else {
        snapshot_parts_with_cmd = ["refactor", command, path];
        &snapshot_parts_with_cmd[..]
    };

    let snapshot_name = [snapshot_name_parts, command_args]
        .into_iter()
        .flatten()
        .join("-");
    let snapshot_name = sanitize_file_name(&snapshot_name);
    let cli_args = [
        &["c2rust-refactor", command],
        command_args,
        &["--rewrite-mode", "alongside", "--"],
        &rustc_args,
    ];
    let debug_expr = shlex::try_join(cli_args.into_iter().flatten().copied()).unwrap();

    assert_snapshot!(snapshot_name, new_rs, &debug_expr);
}

// NOTE: Tests should be listed in alphabetical order.

/// TODO Broken.
/// The generated `fn add` is marked `unsafe` when it doesn't appear it should be.
#[test]
fn test_abstract() {
    refactor("abstract")
        .command_args(&["add(x: i32, y: i32) -> i32", "x + y"])
        .named("abstract.rs")
        .new_expect_compile_error(true)
        .test();
    // no commit
    refactor("abstract")
        .command_args(&[
            "sub<T: Sub<T, Result=T>>(x: T, y: T) -> T",
            "typed!(x, T) - y",
            "x - y",
        ])
        .named("abstract.new")
        .expect_compile_error(true)
        .test();
}

#[test]
fn test_autoretype_array() {
    refactor("rewrite_expr")
        .command_args(&["1 + 1", "2"])
        .named("autoretype_array.rs")
        .test();
    refactor("autoretype").named("autoretype_array.new").test();
}

#[test]
fn test_autoretype_method() {
    refactor("rewrite_expr")
        .command_args(&["1 + 1", "2"])
        .named("autoretype_method.rs")
        .test();
    refactor("autoretype").named("autoretype_method.new").test();
}

#[test]
fn test_bitcast_retype() {
    refactor("bitcast_retype")
        .command_args(&["i32", "u32"])
        .test();
}

/// Users of a complete extern array keep its length when it is replaced by an
/// incomplete declaration of the same symbol.
#[test]
fn test_canonicalize_externs_incomplete_array() {
    refactor("select")
        .named("canonicalize_externs_incomplete_array.rs")
        .command_args(&[
            "target",
            "item(user); desc(foreign_item);",
            ";",
            "canonicalize_externs",
            "lib",
        ])
        .test();
}

#[test]
fn test_collapse_cfg() {
    refactor("test_one_plus_one")
        .named("collapse_cfg.rs")
        .test();
}

#[test]
fn test_collapse_cfg_attr() {
    refactor("test_one_plus_one")
        .named("collapse_cfg_attr.rs")
        .test();
}

#[test]
fn test_convert_exits() {
    refactor("convert_exits").test();
}

#[test]
fn test_convert_exits_skip() {
    refactor("convert_exits")
        .named("convert_exits_skip.rs")
        .test();
}

#[test]
fn test_convert_math_funcs() {
    refactor("convert_math_funcs").test();
}

#[test]
fn test_convert_math_skip() {
    refactor("convert_math_funcs")
        .named("convert_math_skip.rs")
        .test();
}

#[test]
fn test_fix_unused_unsafe() {
    refactor("fix_unused_unsafe").test();
}

#[test]
fn test_fix_unused_unsafe_compile_error() {
    refactor("fix_unused_unsafe")
        .named("fix_unused_unsafe_compile_error.rs")
        .expect_compile_error(true)
        .test();
}

#[test]
fn test_fold_let_assign() {
    refactor("fold_let_assign").test();
}

#[test]
fn test_matcher_def() {
    refactor("rewrite_expr")
        .command_args(&["def!(crate::f)()", "crate::f2()"])
        .named("matcher_def.rs")
        .test()
}

#[test]
fn test_matcher_lit() {
    refactor("rewrite_expr")
        .command_args(&["$x:Lit", "0"])
        .named("matcher_lit.rs")
        .test();
}

#[test]
fn test_matcher_lit_parse() {
    refactor("rewrite_expr")
        .command_args(&["$x:Lit", "parse!(dbg!($x))"])
        .named("matcher_lit_parse.rs")
        .test();
}

#[test]
fn test_matcher_pat_mut() {
    refactor("rewrite_stmts")
        .command_args(&["let __p = __e;", "let __p = __e + 1;"])
        .named("matcher_pat_mut.rs")
        .test();
}

#[test]
fn test_matcher_parse() {
    refactor("rewrite_expr")
        .command_args(&["$e:Expr", "parse!(dbg!($e))"])
        .named("matcher_parse.rs")
        .test();
}

/// TODO Broken.
/// `b: u16` is not replaced with `1000u16`.
#[test]
fn test_matcher_typed() {
    refactor("rewrite_expr")
        .command_args(&["typed!($i:Ident, u16)", "1000u16"])
        .named("matcher_typed.rs")
        .test();
}

/// This test was supposed to test if changes are visible across `commit`s,
/// even when those changes aren't written to the original file
/// (like with the `--rewrite-mode alongside` used by [`refactor`],
/// and unlike with `--rewrite-mode inplace`).
/// However, `commit` is currently broken (see #1605),
/// so this test is not actually testing what it's meant to.
/// The places where `commit`s are supposed to go
/// are left as comments for now until we fix `commit`.
#[test]
fn test_multi_rewrite() {
    refactor("rewrite_expr")
        .command_args(&["1", "2"])
        .named("multi_rewrite.rs")
        .test();
    // commit
    refactor("rewrite_expr")
        .command_args(&["2", "3"])
        .named("multi_rewrite.new")
        .test();
    // commit
}

/// TODO Broken.
/// This panics with the error:
///
/// ```shell
///     thread 'rustc' panicked at 'Could not find an HIR id for NodeId NodeId(61); span=Some(NodeSpan { span: Span { lo: BytePos(237), hi: BytePos(325), ctxt: #0 }, kind: Stmt }), context=Some(NodeContextKey { stmt_index: Some(6), child_path: [], symbol: None, owner: Some(NodeId(8)) })', c2rust-refactor/src/context.rs:927:13
/// ```
#[should_panic]
#[test]
fn test_reconstruct_for_range() {
    refactor("reconstruct_for_range").test();
}

#[test]
fn test_reconstruct_while() {
    refactor("reconstruct_while").test();
}

/// TODO Broken
/// Suffixes are not actually removed.
#[test]
fn test_remove_literal_suffixes() {
    refactor("remove_literal_suffixes").test();
}

#[test]
fn test_remove_paren() {
    refactor("test_one_plus_one")
        .named("remove_paren.rs")
        .test();
}

#[test]
fn test_remove_redundant_casts() {
    refactor("remove_redundant_casts").test();
}

/// The immediate of a SIMD intrinsic is written as a function argument,
/// but rustc lowers it to a const generic argument.
#[cfg(target_arch = "x86_64")]
#[test]
fn test_remove_redundant_casts_simd() {
    refactor("remove_redundant_casts")
        .named("remove_redundant_casts_simd.rs")
        .test();
}

#[test]
fn test_remove_redundant_let_types() {
    refactor("remove_redundant_let_types").test();
}

#[test]
fn test_remove_unused_labels() {
    refactor("remove_unused_labels").test();
}

#[test]
fn test_rename_unnamed() {
    refactor("rename_unnamed").test();
}

#[test]
fn test_rename_unnamed_partial_eq() {
    refactor("rename_unnamed")
        .named("rename_unnamed_partial_eq.rs")
        .test();
}

#[test]
fn test_reorder_derives() {
    refactor("noop")
        .named("reorder_derives.rs")
        .expect_format_error(true)
        .test();
}

#[cfg(target_os = "linux")] // `statvfs` and `statfs64` are Linux only.
#[test]
fn test_reorganize_definitions() {
    refactor("reorganize_definitions")
        .new_expect_compile_error(true)
        .test();
}

#[test]
fn test_reorganize_assoc_items() {
    refactor("reorganize_definitions")
        .named("reorganize_assoc_items.rs")
        .test();
}

#[test]
fn test_reorganize_bitfield_callbacks() {
    refactor("reorganize_definitions")
        .named("reorganize_bitfield_callbacks.rs")
        .test();
}

#[test]
fn test_reorganize_bitfield_ty() {
    refactor("reorganize_definitions")
        .named("reorganize_bitfield_ty.rs")
        .test();
}

#[test]
fn test_reorganize_callback_binders() {
    refactor("reorganize_definitions")
        .named("reorganize_callback_binders.rs")
        .test();
}

/// Two foreign declarations of the same function that differ in the number
/// of parameters are not interchangeable and must not be merged.
#[test]
fn test_reorganize_foreign_fn_arity() {
    refactor("reorganize_definitions")
        .named("reorganize_foreign_fn_arity.rs")
        .test();
}

/// A foreign item, `static` or `fn`, that is renamed to avoid a collision must
/// keep naming the symbol it linked against before the rename.
#[test]
fn test_reorganize_foreign_item_rename() {
    refactor("reorganize_definitions")
        .named("reorganize_foreign_item_rename.rs")
        .test();
}

#[test]
fn test_reorganize_foreign_types() {
    refactor("reorganize_definitions")
        .named("reorganize_foreign_types.rs")
        .test();
}

#[test]
fn test_reorganize_forward_decl_with_local_definition() {
    refactor("reorganize_definitions")
        .named("reorganize_forward_decl_with_local_definition.rs")
        .test();
}

#[test]
fn test_reorganize_higher_ranked_callbacks() {
    refactor("reorganize_definitions")
        .named("reorganize_higher_ranked_callbacks.rs")
        .test();
}

#[test]
fn test_reorganize_identical_data_enums() {
    refactor("reorganize_definitions")
        .named("reorganize_identical_data_enums.rs")
        .test();
}

#[test]
fn test_reorganize_incomplete_array() {
    refactor("reorganize_definitions")
        .named("reorganize_incomplete_array.rs")
        .test();
}

#[test]
fn test_reorganize_moved_local_types() {
    refactor("reorganize_definitions")
        .named("reorganize_moved_local_types.rs")
        .test();
}

#[test]
fn test_reorganize_multi_namespace() {
    refactor("reorganize_definitions")
        .named("reorganize_multi_namespace.rs")
        .test();
}

/// `find_destination_id` decides whether a header belongs to a candidate
/// destination by comparing their names, which must not assume either is
/// ASCII: slicing the header name at the destination name's length in *bytes*
/// panics when that offset falls inside a multi-byte character.
///
/// Module `a` is one byte long, so comparing it against `ü_h` used to split
/// the `ü` in half; the names don't match, so `thing` moves to a new module.
/// Module `é` is the matching case, pinning down that non-ASCII names are
/// still compared correctly rather than merely never matching: `é_h` is named
/// after its parent, so `other` moves into it.
#[test]
fn test_reorganize_non_ascii_ident() {
    refactor("reorganize_definitions")
        .named("reorganize_non_ascii_ident.rs")
        .test();
}

/// A callback and its caller must use the same opaque type when two headers
/// contain copies of the declarations at different source locations.
#[test]
fn test_reorganize_opaque_type_src_loc() {
    refactor("reorganize_definitions")
        .named("reorganize_opaque_type_src_loc.rs")
        .test();
}

#[test]
fn test_reorganize_self_import_destination() {
    refactor("reorganize_definitions")
        .named("reorganize_self_import_destination.rs")
        .test();
}

#[test]
fn test_reorganize_split_namespace_imports() {
    refactor("reorganize_definitions")
        .named("reorganize_split_namespace_imports.rs")
        .test();
}

#[test]
fn test_reorganize_va_list_struct() {
    refactor("reorganize_definitions")
        .named("reorganize_va_list_struct.rs")
        .test();
}

#[test]
fn test_set_unsafety() {
    refactor("select")
        .named("set_unsafety.rs")
        .command_args(&[
            "target",
            "crate; desc(fn || trait || impl);",
            ";",
            "set_unsafety",
            "safe",
        ])
        .test();
}

#[test]
fn test_set_unsafety_trait_impl() {
    for unsafety in ["safe", "unsafe"] {
        refactor("select")
            .named("set_unsafety_trait_impl.rs")
            .command_args(&[
                "target",
                "crate; desc(fn && !name(\"main\"));",
                ";",
                "set_unsafety",
                unsafety,
            ])
            .test();
    }
}

#[test]
fn test_sink_lets() {
    refactor("sink_lets").test();
}

#[test]
fn test_struct_assign_to_update() {
    refactor("struct_assign_to_update").test();
}

#[test]
fn test_struct_merge_updates() {
    refactor("struct_merge_updates")
        .new_expect_compile_error(true)
        .test();
}

#[test]
fn test_test_f_plus_one() {
    refactor("test_f_plus_one").test();
}

#[test]
fn test_test_one_plus_one() {
    refactor("test_one_plus_one").test();
}

#[test]
fn test_test_reflect() {
    refactor("test_reflect").test();
}

#[test]
fn test_uninit_to_default() {
    refactor("uninit_to_default").test();
}
