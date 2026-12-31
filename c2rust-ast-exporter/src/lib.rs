use serde_cbor::{Value, from_slice};
use std::collections::HashMap;
use std::ffi::{CStr, CString, c_char, c_int};
use std::io::{Error, ErrorKind};
use std::path::Path;
use std::slice;
use std::sync::Mutex;

use crate::clang_ast::BuiltinVaListKind;

pub mod clang_ast;

impl Default for BuiltinVaListKind {
    fn default() -> Self {
        Self::CharPtrBuiltinVaList
    }
}

pub fn get_clang_major_version() -> Option<u32> {
    let s = unsafe { CStr::from_ptr(clang_version()) };
    s.to_str()
        .unwrap()
        .split('.')
        .next()
        .unwrap()
        .parse::<u32>()
        .ok()
}

/// The result of exporting one translation unit.
pub struct ExportedAst {
    pub context: clang_ast::AstContext,
    /// The preprocessed source text (directives-only, with comments and line
    /// markers preserved), if it was requested and preprocessing succeeded.
    pub preprocessed: Option<String>,
    /// Whether Clang reported an error, in which case `context` may be incomplete.
    pub clang_failed: bool,
}

/// Runs Clang on `file_path` and returns its untyped AST.
///
/// Fails with [`ErrorKind::Unsupported`] if the file is valid, but not C.
pub fn get_untyped_ast(
    file_path: &Path,
    cc_db: &Path,
    extra_args: &[&str],
    debug: bool,
    emit_preprocessed: bool,
) -> Result<ExportedAst, Error> {
    let (cbors, clang_failed) =
        get_ast_cbors(file_path, cc_db, extra_args, debug, emit_preprocessed);
    let (buffer, preprocessed) = cbors.into_values().next().ok_or_else(|| {
        if clang_failed {
            Error::new(ErrorKind::InvalidData, "Could not parse input file")
        } else {
            Error::new(ErrorKind::Unsupported, "Input file is not C")
        }
    })?;

    // let cbor_path = file_path.with_extension("cbor");
    // let mut cbor_file = File::create(&cbor_path)?;
    // cbor_file.write_all(&buffer[..])?;
    // eprintln!("Dumped CBOR to {}", cbor_path.to_string_lossy());

    let items: Value = from_slice(&buffer[..]).unwrap();

    let context = clang_ast::process(items)
        .map_err(|e| Error::new(ErrorKind::InvalidData, format!("{}", e)))?;
    Ok(ExportedAst {
        context,
        preprocessed,
        clang_failed,
    })
}

/// Maps file names to their CBOR-encoded AST and optional preprocessed source text.
type AstCbors = HashMap<String, (Vec<u8>, Option<String>)>;

/// libClangTooling is not thread-safe, so we must not allow concurrent calls to `ast_exporter`.
static CLANG_MUTEX: Mutex<()> = Mutex::new(());

fn clang_build_path(cc_db: &Path) -> &Path {
    cc_db
        .parent()
        .filter(|path| !path.as_os_str().is_empty())
        .unwrap_or_else(|| Path::new("."))
}

fn get_ast_cbors(
    file_path: &Path,
    cc_db: &Path,
    extra_args: &[&str],
    debug: bool,
    emit_preprocessed: bool,
) -> (AstCbors, bool) {
    let mut args_owned = vec![CString::new("ast_exporter").unwrap()];
    args_owned.push(CString::new(file_path.to_str().unwrap()).unwrap());
    args_owned.push(CString::new("-p").unwrap());
    args_owned.push(CString::new(clang_build_path(cc_db).to_str().unwrap()).unwrap());

    for &arg in extra_args {
        args_owned.push(CString::new(["-extra-arg=", arg].join("")).unwrap())
    }

    let args_ptrs: Vec<*const c_char> = args_owned.iter().map(|x| x.as_ptr()).collect();

    let hashmap;
    let clang_failed;
    unsafe {
        let lock = CLANG_MUTEX.lock().unwrap();
        let ptr = ast_exporter(
            args_ptrs.len() as c_int,
            args_ptrs.as_ptr(),
            debug.into(),
            emit_preprocessed.into(),
        );
        drop(lock);
        hashmap = marshal_result(ptr);
        clang_failed = (*ptr).clang_failed;
        drop_export_result(ptr);
    }
    (hashmap, clang_failed)
}

#[allow(non_camel_case_types)]
#[allow(non_snake_case)]
#[allow(dead_code)]
mod ffi {
    include!(concat!(env!("OUT_DIR"), "/cppbindings.rs"));
}

unsafe extern "C" {
    /// # Safety
    ///
    /// Not thread-safe; must not be called multiple times concurrently.
    // ExportResult *ast_exporter(int argc, char *argv[],
    //                            int debug, int emit_preprocessed);
    fn ast_exporter(
        argc: c_int,
        argv: *const *const c_char,
        debug: c_int,
        emit_preprocessed: c_int,
    ) -> *mut ffi::ExportResult;

    // void drop_export_result(ExportResult *result);
    fn drop_export_result(ptr: *mut ffi::ExportResult);

    fn clang_version() -> *const c_char;
}

unsafe fn marshal_result(result: *const ffi::ExportResult) -> AstCbors {
    let mut output = HashMap::new();

    let n = unsafe { (*result).entries } as isize;
    for i in 0..n {
        let res = unsafe { &*result };

        // Convert name field
        let cname = unsafe { CStr::from_ptr(*res.names.offset(i)) };
        let name = cname.to_str().unwrap().to_owned();

        // Convert CBOR bytes
        let csize = unsafe { *res.sizes.offset(i) };
        let cbytes = unsafe { *res.bytes.offset(i) };
        #[allow(clippy::unnecessary_cast /*, reason = "needed on x86_64-unknown-linux-gnu" */)]
        let bytes = unsafe { slice::from_raw_parts(cbytes, csize as usize) };
        let mut v = Vec::new();
        v.extend_from_slice(bytes);

        // Convert optional preprocessed source text
        let cpreprocessed = unsafe { *res.preprocessed.offset(i) };
        let preprocessed = if cpreprocessed.is_null() {
            None
        } else {
            Some(
                String::from_utf8_lossy(unsafe { CStr::from_ptr(cpreprocessed) }.to_bytes())
                    .into_owned(),
            )
        };

        output.insert(name, (v, preprocessed));
    }
    output
}
