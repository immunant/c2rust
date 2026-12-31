//! `c2rust-transpile` must exit with a non-zero status if and only if Clang fails to parse a file.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::{Command, Output};

/// Transpiles `files`, given as names and contents, in a new directory named after the test.
fn transpile(test: &str, files: &[(&str, &str)], clang_args: &[&str]) -> (PathBuf, Output) {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join(test);
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).unwrap();
    for (name, contents) in files {
        fs::write(dir.join(name), contents).unwrap();
    }

    let output = Command::new(env!("CARGO_BIN_EXE_c2rust-transpile"))
        .args(files.iter().map(|(name, _)| name))
        .arg("--")
        .args(clang_args)
        .current_dir(&dir)
        .output()
        .unwrap();
    (dir, output)
}

#[test]
fn clang_errors_are_failures() {
    let files = [
        (
            "fatal.c",
            "int f(void) { return 1; }\n#include \"missing.h\"\n",
        ),
        (
            "error.c",
            "int g(void) { return 1; }\nint bad = undeclared;\n",
        ),
        ("good.c", "int h(void) { return 1; }\n"),
    ];
    let (dir, output) = transpile("clang_errors_are_failures", &files, &[]);

    let stderr = String::from_utf8(output.stderr).unwrap();
    assert_eq!(output.status.code(), Some(1), "{stderr}");
    let (_, failed_files) = stderr.split_once("Clang reported errors").unwrap();
    assert!(failed_files.contains("fatal.c"), "{failed_files}");
    assert!(failed_files.contains("error.c"), "{failed_files}");
    assert!(!failed_files.contains("good.c"), "{failed_files}");

    // We still translate as much as possible.
    for (name, function) in [
        ("fatal.rs", "fn f"),
        ("error.rs", "fn g"),
        ("good.rs", "fn h"),
    ] {
        let rust = fs::read_to_string(dir.join(name)).unwrap();
        assert!(rust.contains(function), "{name}:\n{rust}");
    }
}

#[test]
fn no_ast_is_a_failure() {
    let files = [("input.c", "int f(void) { return 1; }\n")];
    let (_, output) = transpile("no_ast_is_a_failure", &files, &["--target=invalid"]);
    assert_eq!(output.status.code(), Some(1), "{output:?}");
}

#[test]
fn promoted_warnings_are_not_failures() {
    let files = [("input.c", "char *f(void) { int unused; return \"\"; }\n")];
    let clang_args = ["-Wall", "-Werror", "-Werror=incompatible-pointer-types"];
    let (_, output) = transpile("promoted_warnings_are_not_failures", &files, &clang_args);
    assert!(output.status.success(), "{output:?}");
}

#[test]
fn other_languages_are_not_failures() {
    let files = [
        ("c.c", "int f(void) { return 1; }\n"),
        ("cpp.cpp", "class C {};\n"),
    ];
    let (_, output) = transpile("other_languages_are_not_failures", &files, &[]);
    assert!(output.status.success(), "{output:?}");
    let stderr = String::from_utf8(output.stderr).unwrap();
    assert!(stderr.contains("Input file is not C"), "{stderr}");
}
