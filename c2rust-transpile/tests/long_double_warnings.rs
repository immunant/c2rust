//! `-Wlong-double-abi` must report the uses of `long double` that are incompatible with C,
//! and not those that work.

mod common;

use c2rust_rust_tools::RustEdition;
use log::{Log, Metadata, Record};
use std::fs;
use std::sync::Mutex;
use tempfile::TempDir;

const SOURCE: &str = r#"
struct shared { int tag; long double value; };

extern int printf(const char *, ...);
extern int scanf(const char *, ...);
extern long double returns(int);
extern void out_param(long double *);
extern void struct_param(struct shared *);
extern void callback_param(long double (*)(int));
extern void float128_param(__float128);
extern void value_param(long double);
extern void value_callback_param(void (*)(long double));
long double global;

static long double internal(long double *x) { return *x; }
static void callback(long double x) { (void)x; }

int uses(struct shared *s) {
    long double x = 1;
    printf("%Lf", internal(&x));
    scanf("%Lf", &x);
    out_param(&x);
    struct_param(s);
    callback_param(returns);
    float128_param(1);
    value_param(returns(0));
    value_callback_param(callback);
    return 0;
}
"#;

static WARNINGS: Mutex<Vec<String>> = Mutex::new(Vec::new());

struct WarningCollector;

impl Log for WarningCollector {
    fn enabled(&self, metadata: &Metadata) -> bool {
        metadata.target() == "long-double-abi"
    }

    fn log(&self, record: &Record) {
        if self.enabled(record.metadata()) {
            WARNINGS.lock().unwrap().push(record.args().to_string());
        }
    }

    fn flush(&self) {}
}

fn warnings(target: &str) -> String {
    let dir = TempDir::new().unwrap();
    let source = dir.path().join("long_double.c");
    fs::write(&source, SOURCE).unwrap();
    let (_commands_dir, commands) = c2rust_transpile::create_temp_compile_commands(&[source]);
    c2rust_transpile::transpile(
        common::config(RustEdition::Edition2021),
        &commands,
        &["-w", "-target", target],
    );

    // Leave only the declaration and line, as the rest is the same for every warning.
    let warnings = std::mem::take(&mut *WARNINGS.lock().unwrap());
    let mut warnings = warnings
        .iter()
        .map(|warning| {
            let (location, _) = warning.split_once(") uses a `long double`").unwrap();
            let (name, location) = location.split_once(" (").unwrap();
            let (_, line) = location.split_once("long_double.c:").unwrap();
            let line: usize = line.split(':').next().unwrap().parse().unwrap();
            (line, name)
        })
        .collect::<Vec<_>>();
    warnings.sort();
    warnings
        .iter()
        .map(|(line, name)| format!("{line}: {name}\n"))
        .collect()
}

#[test]
fn warns_about_incompatible_long_doubles() {
    // Set this first, as the transpiler keeps an existing logger.
    log::set_logger(&WarningCollector).unwrap();

    insta::assert_snapshot!(warnings("x86_64-unknown-linux-gnu"), @r"
    6: returns
    7: out_param
    8: struct_param
    9: callback_param
    10: float128_param
    13: global
    18: uses
    21: scanf
    ");
    // `long double` is a binary128 here, so passing it by value doesn't work either.
    insta::assert_snapshot!(warnings("x86_64-unknown-linux-ohos"), @r"
    6: returns
    7: out_param
    8: struct_param
    9: callback_param
    10: float128_param
    11: value_param
    12: value_callback_param
    13: global
    18: uses
    20: printf
    21: scanf
    ");
}
