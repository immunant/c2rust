use std::env::current_dir;
use std::fs;
use std::path::Path;
use std::process::Command;

use c2rust_ast_exporter::get_clang_major_version;
use c2rust_rust_tools::RustEdition;
use c2rust_rust_tools::RustEdition::Edition2021;
use c2rust_rust_tools::RustEdition::Edition2024;
use c2rust_rust_tools::rustc;
use c2rust_rust_tools::sanitize_file_name;
use c2rust_transpile::TranspilerConfig;
use c2rust_transpile::renamer::RUST_KEYWORDS;
use itertools::Itertools;

mod common;
use common::config;

/// Validate that the given C file compiles, then transpile it with the given config.
fn compile_and_transpile_file(c_path: &Path, config: TranspilerConfig, extra_clang_args: &[&str]) {
    let status = Command::new("clang")
        .args([
            "-c",
            "-o",
            "/dev/null",
            "-w", // Disable warnings.
        ])
        .args(extra_clang_args)
        .arg(c_path)
        .status();
    assert!(status.unwrap().success());

    let (_temp_dir, temp_path) =
        c2rust_transpile::create_temp_compile_commands(&[c_path.to_owned()]);
    c2rust_transpile::transpile(
        config,
        &temp_path,
        &[
            &["-w"], // Disable warnings.
            extra_clang_args,
        ]
        .concat(),
    );
}

/// Transpile one input and compare output against the corresponding snapshot.
/// For outputs that vary in different environments,
/// `platform` should be a slice of the platform-specific parts,
/// such as the `target_arch` or  `target_os` or both.
fn transpile_snapshot(
    platform: &[&str],
    c_path: &Path,
    edition: RustEdition,
    expect_compile_error: bool,
    expect_translation_error: bool,
    imported_crates: &[&str],
    extra_clang_args: &[&str],
) {
    let c_file_name = c_path.file_name().unwrap().to_str().unwrap();
    let c_file_name = sanitize_file_name(c_file_name);

    // Some versions of clang can produce results different from their snapshots,
    // those tests append the clang version to the snapshot of the failing test.
    let clang_ver = match (get_clang_major_version().unwrap(), c_file_name.as_str()) {
        // Tests that change @ clang-22
        (22.., "varargs.c") => "clang22",
        (22.., "wide_strings.c") => "clang22",
        (22.., "auto_type.c") => "clang22",

        // Tests that changed @ clang-17

        // The minimum tested clang
        (15.., _) => "clang15",

        // Clang versions bellow 15 test against 15 and hope for the best
        (0.., _) => "clang15",
    };

    let mut cfg = config(edition);
    if expect_translation_error {
        cfg.fail_on_error = false;
    }
    compile_and_transpile_file(c_path, cfg, extra_clang_args);
    let cwd = current_dir().unwrap();
    // The crate name can't have `.`s in it, so use the file stem.
    // This is also why we set it explicitly with `--crate-name`,
    // as once we add `.{platform}`, the crate name derived from
    // the file name won't be valid anymore.
    let crate_name = c_path.file_stem().unwrap().to_str().unwrap();
    let rs_path = c_path.with_extension("rs");
    // We need to move the `.rs` file to a platform/edition-specific name
    // so that they don't overwrite each other.
    let ext = [&[edition.as_str()][..], platform, &[clang_ver][..]]
        .into_iter()
        .flatten()
        .filter(|s| !s.is_empty())
        .join(".");
    let old_rs_path = rs_path;
    let rs_path = old_rs_path.with_extension(format!("{ext}.rs"));
    fs::rename(&old_rs_path, &rs_path).unwrap();

    let rs = fs::read_to_string(&rs_path).unwrap();
    let debug_expr = format!("cat {}", rs_path.display());

    // Replace real paths with placeholders
    let rs = rs.replace(cwd.to_str().unwrap(), ".");

    let snapshot_name = format!("transpile@{c_file_name}.{ext}");

    insta::assert_snapshot!(snapshot_name, &rs, &debug_expr);

    rustc(&rs_path)
        .edition(edition)
        .crate_name(crate_name)
        .expect_error(expect_compile_error)
        .expect_unresolved_imports(imported_crates)
        .run();
}

#[must_use]
struct TranspileTest<'a> {
    c_file_name: &'a str,
    arch_specific: bool,
    os_specific: bool,
    expect_compile_error_edition_2021: bool,
    expect_compile_error_edition_2024: bool,
    expect_translation_error: bool,
    imported_crates: Vec<&'a str>,
    extra_clang_args: Vec<&'a str>,
}

fn transpile(c_file_name: &str) -> TranspileTest {
    TranspileTest {
        c_file_name,
        arch_specific: false,
        os_specific: false,
        expect_compile_error_edition_2021: false,
        expect_compile_error_edition_2024: false,
        expect_translation_error: false,
        imported_crates: Default::default(),
        extra_clang_args: Default::default(),
    }
}

impl<'a> TranspileTest<'a> {
    pub fn arch_specific(self, arch_specific: bool) -> Self {
        Self {
            arch_specific,
            ..self
        }
    }

    pub fn os_specific(self, os_specific: bool) -> Self {
        Self {
            os_specific,
            ..self
        }
    }

    pub fn expect_compile_error_edition_2021(
        self,
        expect_compile_error_edition_2021: bool,
    ) -> Self {
        Self {
            expect_compile_error_edition_2021,
            ..self
        }
    }

    pub fn expect_compile_error_edition_2024(
        self,
        expect_compile_error_edition_2024: bool,
    ) -> Self {
        Self {
            expect_compile_error_edition_2024,
            ..self
        }
    }

    #[allow(unused)] // TODO remove once used
    pub fn expect_compile_error(self, expect_error: bool) -> Self {
        self.expect_compile_error_edition_2021(expect_error)
            .expect_compile_error_edition_2024(expect_error)
    }

    /// Expect some decls to fail translation. Failed decls are omitted from
    /// the output instead of aborting, so the snapshot pins what is rejected.
    pub fn expect_translation_error(self, expect_translation_error: bool) -> Self {
        Self {
            expect_translation_error,
            ..self
        }
    }

    pub fn expect_unresolved_import(mut self, imported_crate: &'a str) -> Self {
        self.imported_crates.push(imported_crate);
        self
    }

    pub fn extra_clang_args(mut self, args: &[&'a str]) -> Self {
        self.extra_clang_args.extend_from_slice(args);
        self
    }

    pub fn run(self) {
        let Self {
            c_file_name,
            arch_specific,
            os_specific,
            expect_compile_error_edition_2021,
            expect_compile_error_edition_2024,
            expect_translation_error,
            imported_crates,
            extra_clang_args,
        } = self;

        let specific_dir_prefix = [arch_specific.then_some("arch"), os_specific.then_some("os")]
            .into_iter()
            .flatten()
            .join("-");
        let c_path = {
            let mut path = Path::new("tests/snapshots").to_owned();
            if !specific_dir_prefix.is_empty() {
                path.push(format!("{specific_dir_prefix}-specific"))
            }
            path.push(c_file_name);
            path
        };

        // Some things transpile differently on Linux vs. macOS,
        // as they use `unsigned long` and `unsigned long long` differently for builtins.
        // This makes snapshot tests trickier, as the output will be OS-dependent.
        // We handle this by adding OS name to the snapshot result filename.
        #[allow(unused)]
        let os = "unknown";

        #[cfg(target_os = "linux")]
        let os = "linux";
        #[cfg(target_os = "macos")]
        let os = "macos";

        // Similarly, some things transpile differently on different architectures.
        #[allow(unused)]
        let arch = "unknown";

        #[cfg(target_arch = "x86")]
        let arch = "x86";
        #[cfg(target_arch = "x86_64")]
        let arch = "x86_64";
        #[cfg(target_arch = "arm")]
        let arch = "arm";
        #[cfg(target_arch = "aarch64")]
        let arch = "aarch64";

        let platform = [arch_specific.then_some(arch), os_specific.then_some(os)]
            .into_iter()
            .flatten()
            .collect::<Vec<_>>();

        transpile_snapshot(
            &platform,
            &c_path,
            Edition2021,
            expect_compile_error_edition_2021,
            expect_translation_error,
            &imported_crates,
            &extra_clang_args,
        );
        transpile_snapshot(
            &platform,
            &c_path,
            Edition2024,
            expect_compile_error_edition_2024,
            expect_translation_error,
            &imported_crates,
            &extra_clang_args,
        );
    }
}

fn generate_keywords_test() {
    // Common keywords we need to filter out.
    let c_keywords = [
        "break", "const", "continue", "else", "enum", "extern", "for", "if", "return", "static",
        "struct", "while", "do", "typeof", "char",
    ];
    let mut c_code = RUST_KEYWORDS
        .iter()
        .filter(|keyword| !c_keywords.contains(keyword))
        .map(|name| format!("void {name}(void) {{}}"))
        .join("\n\n");
    c_code.push('\n');
    let c_path = Path::new("tests/snapshots/keywords.c");
    fs_err::write(c_path, c_code).unwrap();
}

// NOTE: Tests should be listed in alphabetical order.

#[test]
fn test_alloca() {
    transpile("alloca.c").run();
}

#[test]
fn test_arrays() {
    transpile("arrays.c").run();
}

#[test]
fn test_atomics() {
    transpile("atomics.c").run();
}

#[test]
fn test_atomic_function_pointers() {
    transpile("atomic_function_pointers.c").run();
}

#[test]
fn test_auto_type() {
    transpile("auto_type.c").run();
}

#[test]
fn test_bitfields() {
    transpile("bitfields.c").expect_compile_error(true).run();
}

#[test]
fn test_bool() {
    transpile("bool.c").run();
}

#[test]
fn test_builtin_types() {
    transpile("builtin_types.c").run();
}

#[test]
fn test_comments_only() {
    transpile("comments_only.c").run();
}

#[test]
fn test_compound_literals() {
    transpile("compound_literals.c").run();
}

#[test]
fn test_conditions() {
    transpile("conditions.c").run();
}

#[test]
fn test_const_macro_bitfield() {
    transpile("const_macro_bitfield.c")
        .expect_compile_error(true)
        .run();
}

#[test]
fn test_empty_init() {
    transpile("empty_init.c").run();
}

#[test]
fn test_empty_riscv32() {
    transpile("empty_rv32.h")
        .extra_clang_args(&["-target", "riscv32"])
        .run();
}

#[test]
fn test_empty_riscv64() {
    transpile("empty_rv64.h")
        .extra_clang_args(&["-target", "riscv64"])
        .run();
}

#[test]
fn test_enums() {
    transpile("enums.c").run();
}

#[test]
fn test_exprs() {
    transpile("exprs.c").run();
}

#[test]
fn test_factorial() {
    transpile("factorial.c").run();
}

#[test]
fn test_fences() {
    transpile("fences.c").run();
}

#[test]
fn test_fn_attrs() {
    transpile("fn_attrs.c").run();
}

#[test]
fn test_generics() {
    transpile("generics.c").run();
}

#[test]
fn test_gotos() {
    transpile("gotos.c").run();
}

#[test]
fn test_incomplete_arrays() {
    transpile("incomplete_arrays.c").run();
}

#[test]
fn test_insertion() {
    transpile("insertion.c").run();
}

#[test]
fn test_keywords() {
    generate_keywords_test();
    transpile("keywords.c").run();
}

#[test]
fn test_knr_function_pointers() {
    transpile("knr_function_pointers.c").run();
}

#[test]
fn test_lift_const() {
    transpile("lift_const.c").run();
}

#[test]
fn test_long_double_va_arg_aarch64() {
    transpile("long_double_va_arg_aarch64.c")
        .extra_clang_args(&["-target", "aarch64-unknown-linux-gnu"])
        .expect_translation_error(true)
        .run();
}

#[test]
fn test_macro_fns() {
    transpile("macro_fns.c").run();
}

#[test]
fn test_macrocase() {
    transpile("macrocase.c").run();
}

#[test]
fn test_macros() {
    transpile("macros.c").run();
}

#[test]
fn test_main_fn() {
    transpile("main_fn.c").run();
}

#[test]
fn test_opaque_pointer_casts() {
    transpile("opaque_pointer_casts.c").run();
}

#[test]
fn test_out_of_range_lit() {
    transpile("out_of_range_lit.c").run();
}

#[test]
fn test_overflow_128() {
    transpile("overflow_128.c")
        .expect_translation_error(true)
        .run();
}

#[test]
fn test_predefined() {
    transpile("predefined.c").run();
}

#[test]
fn test_raw_keywords() {
    transpile("raw_keywords.c").run();
}

#[test]
fn test_records() {
    transpile("records.c").run();
}

#[test]
fn test_ref_ub() {
    transpile("ref_ub.c").run();
}

#[test]
fn test_renamer() {
    transpile("renamer.c").run();
}

#[test]
fn test_rotate() {
    transpile("rotate.c").run();
}

#[test]
fn test_scalar_init() {
    transpile("scalar_init.c")
        .expect_unresolved_import("f128")
        .run();
}

#[test]
fn test_self_referential_struct() {
    transpile("self_referential_struct.c").run();
}

#[test]
fn test_side_effects() {
    transpile("side_effects.c").run();
}

#[test]
fn test_static_assert() {
    transpile("static_assert.c").run();
}

#[test]
fn test_frame_address() {
    transpile("frame_address.c").run();
}

#[test]
fn test_return_address() {
    transpile("return_address.c").run();
}

#[test]
fn test_return_addr_helpers() {
    transpile("return_addr_helpers.c").run();
}

#[test]
fn test_str_init() {
    transpile("str_init.c").run();
}

#[test]
fn test_typedefidx() {
    transpile("typedefidx.c").run();
}

#[test]
fn test_types_compatible() {
    transpile("types_compatible.c").run();
}

#[test]
fn test_volatile() {
    transpile("volatile.c").run();
}

// arch-specific

#[test]
fn test_asm() {
    #[cfg(target_arch = "x86_64")]
    transpile("asm.c")
        .arch_specific(true)
        .expect_unresolved_import("c2rust_asm_casts")
        .run();
    #[cfg(not(target_arch = "x86_64"))]
    transpile("asm.c").arch_specific(true).run();
}

#[test]
#[cfg(target_arch = "x86_64")]
fn test_long_double_args() {
    transpile("long_double_args.c")
        .arch_specific(true)
        .expect_unresolved_import("c2rust_long_double")
        .expect_unresolved_import("f128")
        .run();
}

#[test]
fn test_spin() {
    transpile("spin.c").arch_specific(true).run();
}

#[test]
fn test_simd_build_files_on_workspace_toolchain() {
    let fixture = tempfile::tempdir().unwrap();
    let c_path = fixture.path().join("simd.c");
    fs::write(
        &c_path,
        concat!(
            include_str!("snapshots/arch-specific/spin.c"),
            r#"
#if defined(__x86_64__) || defined(__i386__)
#include <immintrin.h>
__attribute__((target("avx512vl")))
__m256i abs_epi64(__m256i value) { return _mm256_abs_epi64(value); }
#endif
"#,
        ),
    )
    .unwrap();

    let build_dir = fixture.path().join("translated");
    let mut cfg = config(Edition2021);
    cfg.emit_modules = true;
    cfg.emit_build_files = true;
    cfg.output_dir = Some(build_dir.clone());
    compile_and_transpile_file(&c_path, cfg, &[]);
    let lib_path = build_dir.join("lib.rs");
    rustc(&lib_path).crate_name("simd").run();
    rustc(&lib_path)
        .crate_name("simd")
        .current_toolchain()
        .run();
}

#[test]
fn test_vm_x86() {
    transpile("vm_x86.c").arch_specific(true).run();
}

// os-specific

#[test]
fn test_call_only_once() {
    transpile("call_only_once.c").os_specific(true).run();
}

#[test]
fn test_f128() {
    transpile("f128.c")
        .expect_unresolved_import("f128")
        .expect_unresolved_import("num_traits")
        .os_specific(true)
        .run();
}

#[test]
fn test_macros_os_specific() {
    transpile("macros.c").os_specific(true).run();
}

#[test]
fn test_rnd() {
    transpile("rnd.c").os_specific(true).run();
}

#[test]
fn test_rotate_os_specific() {
    transpile("rotate.c").os_specific(true).run();
}

#[test]
fn test_sigign() {
    transpile("sigign.c")
        .os_specific(true)
        .expect_unresolved_import("libc")
        .run();
}

#[test]
fn test_types() {
    transpile("types.c")
        .os_specific(true)
        .expect_unresolved_import("libc")
        .run();
}

#[test]
fn test_wide_strings() {
    transpile("wide_strings.c")
        .os_specific(true)
        .expect_unresolved_import("libc")
        .run();
}

#[test]
fn test_zero_init_typedef_reorg_imports() {
    let c_path = Path::new("tests/snapshots/zero_init_typedef_reorg.c");
    let mut cfg = config(Edition2021);
    cfg.reorganize_definitions = true;
    cfg.disable_refactoring = true;
    compile_and_transpile_file(c_path, cfg, &[]);

    let rs_path = c_path.with_extension("rs");
    rustc(&rs_path)
        .edition(Edition2021)
        .crate_name("zero_init_typedef_reorg")
        .run();
}

#[test]
fn test_knr_reorg_imports() {
    let c_path = Path::new("tests/snapshots/knr_reorg_imports.c");
    let mut cfg = config(Edition2021);
    cfg.reorganize_definitions = true;
    cfg.disable_refactoring = true;
    compile_and_transpile_file(c_path, cfg, &[]);

    let rs_path = c_path.with_extension("rs");
    rustc(&rs_path)
        .edition(Edition2021)
        .crate_name("knr_reorg_imports")
        .run();
}

#[test]
#[cfg(target_os = "linux")]
fn test_ssize_t_from_stdio() {
    // `ssize_t` must translate to `isize` no matter which system header
    // declared it in a given translation unit (glibc declares it in
    // sys/types.h, stdio.h, unistd.h, and others, each guarded so the first
    // one included wins); otherwise translation units within one crate
    // disagree about what `ssize_t` is.
    let c_path = Path::new("tests/snapshots/ssize_t_stdio.c");
    compile_and_transpile_file(c_path, config(Edition2021), &[]);

    let rs_path = c_path.with_extension("rs");
    let rs = fs::read_to_string(rs_path).unwrap();
    assert!(
        rs.contains("pub type ssize_t = isize;"),
        "expected `ssize_t` to translate to `isize`, got:\n{rs}"
    );
}

// arch-os-specific

#[test]
#[cfg(all(target_arch = "x86_64", target_os = "linux"))]
fn test_long_double_va_arg() {
    transpile("long_double_va_arg.c")
        .arch_specific(true)
        .os_specific(true)
        .expect_translation_error(true)
        .expect_unresolved_import("c2rust_long_double")
        .expect_unresolved_import("f128")
        .run();
}

#[test]
fn test_varargs() {
    transpile("varargs.c")
        .arch_specific(true)
        .os_specific(true)
        .run();
}

fn transpile_with_c_decl_map_snapshot(c_path: &Path) {
    compile_and_transpile_file(c_path, config(Default::default()), &[]);

    let c_decls_path = c_path.with_extension("c_decls.json");
    let snapshot_name = format!("c_decls@{}", c_path.file_name().unwrap().to_str().unwrap());
    let debug_expr = format!("cat {}", c_decls_path.display());
    let json: serde_json::Value =
        serde_json::from_str(&fs::read_to_string(&c_decls_path).unwrap()).unwrap();
    insta::assert_json_snapshot!(snapshot_name, json, &debug_expr);
}

#[test]
fn test_c_decls_directives() {
    let c_path = Path::new("tests/c_decls_snapshots/directives.c");
    transpile_with_c_decl_map_snapshot(c_path);
}

#[test]
fn test_c_decls_line_directives() {
    let c_path = Path::new("tests/c_decls_snapshots/line_directives.c");
    transpile_with_c_decl_map_snapshot(c_path);
}

#[test]
fn test_c_decls_nh() {
    let c_path = Path::new("tests/c_decls_snapshots/nh.c");
    transpile_with_c_decl_map_snapshot(c_path);
}
