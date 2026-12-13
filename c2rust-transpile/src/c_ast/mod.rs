use crate::c_ast::iterators::{immediate_children_all_types, NodeVisitor};
use crate::iterators::{DFNodes, SomeId};
use c2rust_ast_builder::properties::Mutability;
use c2rust_ast_exporter::clang_ast::LRValue;
use indexmap::{IndexMap, IndexSet};
use itertools::Itertools;
use std::cell::RefCell;
use std::cmp::{Ordering, Reverse};
use std::collections::{HashMap, HashSet};
use std::ffi::OsStr;
use std::fmt::{self, Debug, Display};
use std::ops::Index;
use std::path::{Path, PathBuf};
use std::rc::Rc;
use std::{iter, mem};
use syn::BinOp;

pub use self::conversion::*;
pub use self::print::Printer;
pub use c2rust_ast_exporter::clang_ast::{BuiltinVaListKind, SrcFile, SrcLoc, SrcSpan};

mod conversion;
pub mod iterators;
mod print;

#[derive(Eq, PartialEq, Ord, PartialOrd, Hash, Copy, Clone)]
pub struct CTypeId(pub u64);

#[derive(Eq, PartialEq, Ord, PartialOrd, Hash, Copy, Clone)]
pub struct CExprId(pub u64);

#[derive(Eq, PartialEq, Ord, PartialOrd, Hash, Copy, Clone)]
pub struct CDeclId(pub u64);

#[derive(Eq, PartialEq, Ord, PartialOrd, Hash, Copy, Clone)]
pub struct CStmtId(pub u64);

// Custom Debug implementations that don't add newlines even in pretty-printed format

impl Debug for CTypeId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "CTypeId({})", self.0)
    }
}

impl Debug for CExprId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "CExprId({})", self.0)
    }
}

impl Debug for CDeclId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "CDeclId({})", self.0)
    }
}

impl Debug for CStmtId {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "CStmtId({})", self.0)
    }
}

// These are references into particular variants of AST nodes
pub type CLabelId = CStmtId; // Labels point into the 'StmtKind::Label' that declared the label
pub type CFieldId = CDeclId; // Records always contain 'DeclKind::Field's
pub type CParamId = CDeclId; // Parameters always contain 'DeclKind::Variable's
pub type CFuncTypeId = CTypeId; // Function declarations always have types which are 'TypeKind::Function'
pub type CRecordId = CDeclId; // Record types need to point to 'DeclKind::Record'
pub type CTypedefId = CDeclId; // Typedef types need to point to 'DeclKind::Typedef'
pub type CEnumId = CDeclId; // Enum types need to point to 'DeclKind::Enum'
pub type CEnumConstantId = CDeclId; // Enum's need to point to child 'DeclKind::EnumConstant's

/// AST context containing all of the nodes in the Clang AST
#[derive(Debug, Clone, Default)]
pub struct TypedAstContext {
    main_file: PathBuf,

    c_types: HashMap<CTypeId, CType>,
    c_exprs: HashMap<CExprId, CExpr>,
    c_stmts: HashMap<CStmtId, CStmt>,

    /// Decls require a stable iteration order as this map will be
    /// iterated over export all defined types during translation.
    c_decls: IndexMap<CDeclId, CDecl>,

    pub c_decls_top: Vec<CDeclId>,
    pub c_main: Option<CDeclId>,

    /// record fields and enum constants
    pub parents: HashMap<CDeclId, CDeclId>,

    /// Mapping from [`FileId`] to [`SrcFile`]. Deduplicated by file path.
    files: Vec<SrcFile>,

    /// Mapping from clang `fileid` to translator [`FileId`].
    file_map: Vec<FileId>,

    /// Vector of include paths, indexed by [`FileId`]. Each include path is the
    /// sequence of `#include` statement locations and the file being included at
    /// that location.
    include_map: Vec<Vec<SrcLoc>>,

    /// Names of the labels defined in the C source code.
    pub label_names: IndexMap<CLabelId, Rc<str>>,

    /// Maps expressions to the stack of macro invocations that expanded to them.
    pub(crate) macro_invocations: IndexMap<CExprId, Vec<Rc<MacroInvocationInfo>>>,

    /// Maps macro decls to the invocation sites that use them.
    pub(crate) macro_expansions: IndexMap<CDeclId, Vec<Rc<MacroInvocationInfo>>>,

    /// map expressions to the text of the macro invocation they expanded from,
    /// if any
    pub macro_expansion_text: IndexMap<CExprId, String>,

    pub comments: Vec<Located<String>>,

    /// The key is the typedef decl being squashed away,
    /// and the value is the decl id to the corresponding structure
    pub prenamed_decls: IndexMap<CDeclId, CDeclId>,

    pub va_list_kind: BuiltinVaListKind,
    pub target: String,

    /// Maps the `PULLBACK_KINDS` to the compiler-provided type that they had originally.
    /// If a key is not present, it means that the compiler did not provide that type.
    replaced_type_kinds: HashMap<CTypeKind, CTypeKind>,
}

/// Information about a single macro invocation.
#[derive(Debug)]
pub(crate) struct MacroInvocationInfo {
    /// The expression that the invocation expanded into.
    pub(crate) expr_id: CExprId,

    /// The macro that was called.
    pub(crate) macro_id: CDeclId,

    /// If `macro_id` is a functional macro, the value of the known named arguments that were
    /// passed to the macro. This is not guaranteed to hold every argument the macro needs, only
    /// those that were found and exported by the C++ exporter.
    pub(crate) arguments: HashMap<String, CExprId>,
}

/// Comments associated with a typed AST context
#[derive(Debug, Clone)]
pub struct CommentContext {
    comments_by_file: HashMap<FileId, RefCell<Vec<Located<String>>>>,
}

#[derive(Debug, Clone)]
pub struct DisplaySrcSpan {
    file: Option<PathBuf>,
    loc: SrcSpan,
}

impl Display for DisplaySrcSpan {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        if let Some(ref file) = self.file {
            write!(
                f,
                "{}:{}:{}",
                file.display(),
                self.loc.begin_line,
                self.loc.begin_column
            )
        } else {
            Debug::fmt(self, f)
        }
    }
}

pub type FileId = usize;

/// Represents some AST node possibly with source location information bundled with it
#[derive(Debug, Clone)]
pub struct Located<T> {
    pub loc: Option<SrcSpan>,
    pub kind: T,
}

impl<T> Located<T> {
    pub fn begin_loc(&self) -> Option<SrcLoc> {
        self.loc.map(|loc| loc.begin())
    }
    pub fn end_loc(&self) -> Option<SrcLoc> {
        self.loc.map(|loc| loc.end())
    }

    pub fn with_kind<U>(&self, kind: U) -> Located<U> {
        Located {
            loc: self.loc,
            kind,
        }
    }
}

/// This holds a [`SrcLoc`] and its [`include_path`](TypedAstContext::include_path)
/// such that it is naturally ordered.
///
/// The include path starts from where the item is first included,
/// working its way back to the last include path,
/// which contains the definition of the item.
/// Thus, to compare them, we compare the include path first
/// and then the definition's location.
#[derive(PartialEq, Eq, Debug)]
struct SrcLocInclude<'a> {
    loc: SrcLoc,
    include_path: &'a [SrcLoc],
}

impl SrcLocInclude<'_> {
    fn cmp_iter(&self) -> impl Iterator<Item = SrcLoc> + '_ {
        // See docs on `Self` for why this is the right comparison.
        let Self { loc, include_path } = *self;
        include_path.iter().copied().chain([loc])
    }
}

impl Ord for SrcLocInclude<'_> {
    fn cmp(&self, other: &Self) -> Ordering {
        self.cmp_iter().cmp(other.cmp_iter())
    }
}

impl PartialOrd for SrcLocInclude<'_> {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

/// The range of source code locations for a C declaration.
#[derive(Copy, Clone)]
pub struct CDeclSrcRange {
    /// The earliest position where this declaration or its documentation might start.
    pub earliest_begin: SrcLoc,
    /// A position by which this declaration itself is known to have begun.
    /// Attributes or return type may possibly precede this position.
    pub strict_begin: SrcLoc,
    /// The end of the declaration, except for possible trailing semicolon.
    pub end: SrcLoc,
}

impl TypedAstContext {
    // TODO: build the TypedAstContext during initialization, rather than
    // building an empty one and filling it later.
    pub fn new(input_path: &Path, clang_files: &[SrcFile]) -> TypedAstContext {
        let main_file = input_path.to_owned();

        let mut include_map = vec![];
        for mut cur in clang_files {
            let mut include_path = vec![];
            while let Some(include_loc) = &cur.include_loc {
                include_path.push(*include_loc);
                cur = &clang_files[include_loc.fileid as usize];
            }
            include_path.reverse();
            // The first include should be from the input file.
            // If this is false, then we haven't found the full, correct include path.
            if let Some(root_include_path) = cur.path.as_deref() {
                assert_eq!(root_include_path, input_path);
            }
            include_map.push(include_path);
        }

        // Deduplicate paths, converting clang `fileid`s to our `FileId`s.
        let mut files: Vec<SrcFile> = vec![];
        let mut file_map: Vec<FileId> = vec![];
        for file in clang_files {
            if let Some(existing) = files.iter().position(|f| f.path == file.path) {
                file_map.push(existing);
            } else {
                file_map.push(files.len());
                files.push(file.clone());
            }
        }

        // Ensure that the main file is actually present. This is not the case if it is empty,
        // in which case the AST exporter's visitor would have never observed it.
        if !files.iter().any(|f| f.path.as_ref() == Some(&main_file)) {
            file_map.push(files.len());
            files.push(SrcFile {
                path: Some(main_file.clone()),
                include_loc: None,
            });
        }

        TypedAstContext {
            main_file,
            files,
            file_map,
            include_map,
            ..Default::default()
        }
    }

    pub fn display_loc(&self, loc: &Option<SrcSpan>) -> Option<DisplaySrcSpan> {
        loc.as_ref().map(|loc| DisplaySrcSpan {
            file: self.files[self.file_map[loc.fileid as usize]].path.clone(),
            loc: *loc,
        })
    }

    pub fn get_source_path<'a, T>(&'a self, node: &Located<T>) -> Option<&'a Path> {
        self.file_id(node)
            .and_then(|fileid| self.get_file_path(fileid))
    }

    pub fn get_file_path(&self, id: FileId) -> Option<&Path> {
        self.files[id].path.as_deref()
    }

    /// Lookup the include path for `loc`.
    /// The first [`SrcLoc`] returned should have been included from the input/main file.
    pub fn include_path(&self, loc: SrcLoc) -> &[SrcLoc] {
        let includes = &self.include_map[self.file_map[loc.fileid as usize]][..];
        if cfg!(debug_assertions) {
            if let Some(root_include) = includes.first() {
                let file_id = self.file_map[root_include.fileid as usize];
                // headers included via `-include` will not have an include path
                if let Some(path) = self.get_file_path(file_id) {
                    assert_eq!(path, self.main_file.as_path());
                }
            }
        }
        includes
    }

    /// Compare a [`SrcLoc`] based on its include path.
    pub fn cmp_loc_include(&self, loc: SrcLoc) -> impl Ord + Debug + '_ {
        SrcLocInclude {
            loc,
            include_path: self.include_path(loc),
        }
    }

    /// Compare a [`SrcSpan`] based on its include path.
    pub fn cmp_span_include<'a>(&'a self, span: &SrcSpan) -> impl Ord + Debug + 'a {
        self.cmp_loc_include(span.begin())
    }

    /// Compare a [`Located`] based on its include path.
    pub fn cmp_located_include<'a, T>(&'a self, located: &Located<T>) -> impl Ord + Debug + 'a {
        located.loc.map(|span| self.cmp_span_include(&span))
    }

    pub fn loc_to_string(&self, loc: SrcLoc) -> String {
        let SrcLoc {
            fileid,
            line,
            column,
        } = loc;
        let file_id = self.file_map[fileid as usize];
        let path = self
            .get_file_path(file_id)
            .unwrap_or_else(|| Path::new("?"));
        let path = path.display();
        format!("(fileid {fileid}) {path}:{line}:{column}")
    }

    pub fn loc_to_string_with_include_path(&self, loc: SrcLoc) -> String {
        iter::once(&loc)
            .chain(self.include_path(loc))
            .map(|&loc| self.loc_to_string(loc))
            .join("\n    included from ")
    }

    pub fn get_file_include_line_number(&self, file: FileId) -> Option<u64> {
        self.include_map[file].first().map(|loc| loc.line)
    }

    pub fn find_file_id(&self, path: &Path) -> Option<FileId> {
        self.files
            .iter()
            .position(|f| f.path.as_ref().map_or(false, |p| p == path))
    }

    pub fn file_id<T>(&self, located: &Located<T>) -> Option<FileId> {
        located
            .loc
            .as_ref()
            .and_then(|loc| self.file_map.get(loc.fileid as usize).copied())
    }

    pub fn get_src_loc(&self, id: SomeId) -> Option<SrcSpan> {
        use SomeId::*;
        match id {
            Stmt(id) => self.index(id).loc,
            Expr(id) => self.index_unwrap_parens(id).loc,
            Decl(id) => self.index(id).loc,
            Type(id) => self.index(id).loc,
        }
    }

    pub fn contains_node(&self, id: SomeId) -> bool {
        use SomeId::*;
        match id {
            Stmt(id) => self.c_stmts.contains_key(&id),
            Expr(id) => self.c_exprs.contains_key(&id),
            Decl(id) => self.c_decls.contains_key(&id),
            Type(id) => self.c_types.contains_key(&id),
        }
    }

    /// Construct a map from top-level decls in the main file to their source ranges.
    pub fn top_decl_locs(&self) -> IndexMap<CDeclId, CDeclSrcRange> {
        let mut name_loc_map = IndexMap::new();
        let mut prev_end_loc = SrcLoc {
            fileid: 0,
            line: 0,
            column: 0,
        };
        // Sort decls by source location so we can reason about the possibly comment-containing gaps
        // between them.
        let mut decls_sorted = self.c_decls_top.clone();
        // Break ties in `begin_loc` (e.g. from `int a, b;`) using `end_loc`.
        decls_sorted
            .sort_by_key(|decl| (self.c_decls[decl].begin_loc(), self.c_decls[decl].end_loc()));
        for decl_id in &decls_sorted {
            let decl = &self.c_decls[decl_id];
            let begin_loc: SrcLoc = decl.begin_loc().expect("no begin loc for top-level decl");
            let end_loc: SrcLoc = decl.end_loc().expect("no end loc for top-level decl");

            // Skip fileid 0; this is not a real file, so these source locations aren't important.
            if begin_loc.fileid == 0 {
                continue;
            }
            if begin_loc == end_loc {
                log::warn!(
                    "zero-length source range for top-level decl; skipping. source ranges for \
                    top-level decls may be incorrect.\ndecl: {decl:?}"
                );
                continue;
            }

            // If encountering a new file, reset end of last top-level decl.
            if prev_end_loc.fileid != begin_loc.fileid {
                prev_end_loc = SrcLoc {
                    fileid: begin_loc.fileid,
                    line: 1,
                    column: 1,
                }
            }

            // This definition ends before the previous one does, i.e. it is nested.
            // This does not generally occur for regular definitions, e.g. variables within
            // functions, because the variables will not be top-level decls. But it can occur
            // for macros defined inside functions, since all macros are top-level decls!
            let is_nested = end_loc < prev_end_loc;

            // Clang emits declarations of builtins (and opaque types such as when encountering
            // `struct undeclared *`) at their first usage site. This means that they are usually
            // nested within another function, and (at least with how the C AST is currently
            // exported) they have an end location with line and column zero. Fix this up before
            // continuing to maintain the invariant that begin is not ordered after end.
            if is_nested
                && end_loc.line == 0
                && end_loc.column == 0
                && !(begin_loc.line == 0 && begin_loc.column == 0)
            {
                log::debug!("skipping nested decl with zero end line/col: {decl:?}");
                continue;
            }

            // If the beginning is not ordered after the end, skip this decl and warn.
            if begin_loc > end_loc {
                log::warn!(
                    "backward source range for top-level decl; skipping. source ranges for \
                    top-level decls may be incorrect.\ndecl: {decl:?}"
                );
                continue;
            }

            // End of the previous decl is the start of comments pertaining to the current one.
            let earliest_begin_loc = if is_nested { begin_loc } else { prev_end_loc };

            // Include only decls from the main file.
            if self.c_decls_top.contains(decl_id)
                && self.get_source_path(decl) == Some(&self.main_file)
            {
                // For multiple decls, e.g. `int a, b;`, `begin_loc` is shared, in which case it is
                // earlier than `earliest_begin_loc` for decls after the first; to maintain their
                // relative order we must either move `earliest_begin_loc` earlier or move
                // `begin_loc` later.
                // For now, we move `begin_loc` later, so that the range used by each variable from
                // a multiple decl does not overlap the others. If other tooling would benefit more
                // from maximal but overlapping ranges, we could go the other way.
                let begin_loc = begin_loc.max(earliest_begin_loc);
                let entry = CDeclSrcRange {
                    earliest_begin: earliest_begin_loc,
                    strict_begin: begin_loc,
                    end: end_loc,
                };
                name_loc_map.insert(*decl_id, entry);
            }
            if !is_nested {
                prev_end_loc = end_loc;
            }
        }
        name_loc_map
    }

    pub fn iter_decls(&self) -> indexmap::map::Iter<'_, CDeclId, CDecl> {
        self.c_decls.iter()
    }

    pub fn iter_mut_decls(&mut self) -> indexmap::map::IterMut<'_, CDeclId, CDecl> {
        self.c_decls.iter_mut()
    }

    pub fn get_decl(&self, key: &CDeclId) -> Option<&CDecl> {
        self.c_decls.get(key)
    }

    /// Returns whether the expression is indexable, meaning that it can have a subscript
    /// applied to it.
    pub(crate) fn expr_is_indexable(&self, expr_id: CExprId) -> bool {
        let Some(type_id) = self[expr_id].kind.get_type() else {
            return false;
        };
        let type_kind = &self.resolve_type(type_id).kind;
        type_kind.is_pointer() || type_kind.is_vector()
    }

    pub fn is_null_expr(&self, expr_id: CExprId) -> bool {
        use CExprKind::*;
        match self.index_unwrap_parens(expr_id).kind {
            ExplicitCast(_, _, CastKind::NullToPointer, _, _)
            | ImplicitCast(_, _, CastKind::NullToPointer, _, _) => true,

            ExplicitCast(ty, e, CastKind::BitCast, _, _)
            | ImplicitCast(ty, e, CastKind::BitCast, _, _) => {
                self.resolve_type(ty.ctype).kind.is_pointer() && self.is_null_expr(e)
            }

            _ => false,
        }
    }

    /// Returns whether a cast from `source_type_id` to `target_type_id` is a cast from a `mut`
    /// pointer to a `const` pointer, with the same pointee type and otherwise the same qualifiers.
    pub(crate) fn is_mut_to_const_pointer_cast(
        &self,
        source_type_id: CTypeId,
        target_type_id: CTypeId,
    ) -> bool {
        let source_type_kind = &self.resolve_type(source_type_id).kind;
        let target_type_kind = &self.resolve_type(target_type_id).kind;

        // Only pointer-to-pointer casts.
        let CTypeKind::Pointer(source_pointee_type_id) = *source_type_kind else {
            return false;
        };
        let CTypeKind::Pointer(target_pointee_type_id) = *target_type_kind else {
            return false;
        };

        let CQualTypeId {
            qualifiers: mut source_qualifiers,
            ctype: source_ctype,
        } = source_pointee_type_id;
        let CQualTypeId {
            qualifiers: mut target_qualifiers,
            ctype: target_ctype,
        } = target_pointee_type_id;

        // Only mut to const casts.
        if source_qualifiers.is_const || !target_qualifiers.is_const {
            return false;
        }

        // Are the pointee types and the qualifiers other than `is_const` equal?
        source_qualifiers.is_const = false;
        target_qualifiers.is_const = false;
        self.types_eq(
            source_ctype,
            target_ctype,
            &TypedAstContext::resolve_type_id,
        ) && source_qualifiers == target_qualifiers
    }

    /// Predicate for struct, union, and enum declarations without
    /// bodies. These forward declarations are suitable for use as
    /// the targets of pointers
    pub fn is_forward_declared_type(&self, typ: CTypeId) -> bool {
        use CDeclKind::*;
        || -> Option<()> {
            let decl_id = self.resolve_type(typ).kind.as_underlying_decl()?;
            matches!(
                self[decl_id].kind,
                Struct { fields: None, .. }
                    | Union { fields: None, .. }
                    | Enum {
                        underlying_type_id: None,
                        ..
                    }
            )
            .then(|| ())
        }()
        .is_some()
    }

    /// Returns whether `typ` is a chain of typedefs that ends in `__builtin_va_list`,
    /// thus naming the type clang uses to represent `va_list`s.
    /// This works on all architectures, but does not work in situations where typedefs are
    /// resolved/bypassed, such as with array-to-pointer decay.
    pub fn is_builtin_va_list(&self, mut typ: CTypeId) -> bool {
        loop {
            // Skip over Elaborated types
            let mut kind = &self.index(typ).kind;

            while let &CTypeKind::Elaborated(typ) = kind {
                kind = &self.index(typ).kind;
            }

            // TODO: Rust 1.65: use let-else
            let decl = match kind {
                &CTypeKind::Typedef(decl) => decl,
                _ => return false,
            };
            let (name, qtyp) = match &self.index(decl).kind {
                &CDeclKind::Typedef { ref name, typ, .. } => (name, typ),
                _ => panic!("Typedef decl did not point to a typedef"),
            };

            if name == "__builtin_va_list" {
                return true;
            }

            typ = qtyp.ctype;
        }
    }

    /// Returns whether `typ` is the architecture-specific type used for `va_list`.
    /// Returns `false` for architectures where `va_list` is a generic pointer type.
    pub fn is_va_list_struct(&self, typ: CTypeId) -> bool {
        use BuiltinVaListKind::*;

        match self.va_list_kind {
            // No special identification is possible with generic types.
            CharPtrBuiltinVaList | VoidPtrBuiltinVaList => false,

            // ARM32:
            // typedef struct __va_list {
            //     void *__ap;
            // } __builtin_va_list;

            // ARM64:
            // typedef struct __va_list {
            //     void *__stack;
            //     void *__gr_top;
            //     void *__vr_top;
            //     int __gr_offs;
            //     int __vr_offs;
            // } __builtin_va_list;
            AAPCSABIBuiltinVaList | AArch64ABIBuiltinVaList => {
                // TODO: Rust 1.65: use let-else
                let decl = match self.resolve_type(typ).kind {
                    CTypeKind::Struct(decl) => decl,
                    _ => return false,
                };
                let name = match &self[decl].kind {
                    CDeclKind::Struct {
                        name: Some(name), ..
                    } => name,
                    _ => return false,
                };

                name == "__va_list"
            }

            // X86-64:
            // typedef struct __va_list_tag {
            //     unsigned int gp_offset;
            //     unsigned int fp_offset;
            //     void *overflow_arg_area;
            //     void *reg_save_area;
            // } __builtin_va_list[1];

            // Power:
            // typedef struct __va_list_tag {
            //     unsigned char gpr;
            //     unsigned char fpr;
            //     unsigned short reserved;
            //     char *overflow_arg_area;
            //     char *reg_save_area;
            // } __builtin_va_list[1];
            X86_64ABIBuiltinVaList | PowerABIBuiltinVaList => {
                // TODO: Rust 1.65: use let-else
                let inner = match self.resolve_type(typ).kind {
                    CTypeKind::ConstantArray(inner, 1) => inner,
                    // Account for array-to-pointer decay in function parameters.
                    CTypeKind::Pointer(CQualTypeId { ctype: inner, .. }) => inner,
                    _ => return false,
                };
                let decl = match self.resolve_type(inner).kind {
                    CTypeKind::Struct(decl) => decl,
                    _ => return false,
                };
                let name = match &self[decl].kind {
                    CDeclKind::Struct {
                        name: Some(name), ..
                    } => name,
                    _ => return false,
                };

                name == "__va_list_tag"
            }

            kind => unimplemented!("va_list type {:?} not yet implemented", kind),
        }
    }

    /// Returns whether `typ` is a C `va_list`.
    pub fn is_va_list(&self, typ: CTypeId) -> bool {
        self.is_builtin_va_list(typ) || self.is_va_list_struct(typ)
    }

    /// Predicate for function pointers
    pub fn is_function_pointer(&self, typ: CTypeId) -> bool {
        let resolved_ctype = self.resolve_type(typ);
        use CTypeKind::*;
        if let Pointer(p) = resolved_ctype.kind {
            matches!(self.resolve_type(p.ctype).kind, Function { .. })
        } else {
            false
        }
    }

    /// Returns the length of an array type, or panics.
    pub fn array_len(&self, typ: CTypeId) -> usize {
        match self.resolve_type(typ).kind {
            CTypeKind::ConstantArray(_, len) => len,
            ref kind => panic!("CTypeId {typ:?} is {kind:?}, not a ConstantArray"),
        }
    }

    /// Can the given field decl be a flexible array member?
    pub fn maybe_flexible_array(&self, typ: CTypeId) -> bool {
        let field_ty = self.resolve_type(typ);
        use CTypeKind::*;
        matches!(field_ty.kind, IncompleteArray(_) | ConstantArray(_, 0 | 1))
    }

    pub fn get_pointee_qual_type(&self, typ: CTypeId) -> Option<CQualTypeId> {
        let resolved_ctype = self.resolve_type(typ);
        if let CTypeKind::Pointer(p) = resolved_ctype.kind {
            Some(p)
        } else {
            None
        }
    }

    /// Returns the expression inside any number of nested parentheses.
    pub fn unwrap_parens(&self, mut expr_id: CExprId) -> CExprId {
        while let CExprKind::Paren(_, subexpr) = self[expr_id].kind {
            expr_id = subexpr;
        }

        expr_id
    }

    /// Same as the index operator, but unwraps `Paren` expressions.
    pub fn index_unwrap_parens(&self, expr_id: CExprId) -> &CExpr {
        &self[self.unwrap_parens(expr_id)]
    }

    /// Returns the expression inside an `__extension__` operator.
    pub fn resolve_extension(&self, expr_id: CExprId) -> CExprId {
        if let CExprKind::Unary(_, CUnOp::Extension, subexpr, _) =
            self.index_unwrap_parens(expr_id).kind
        {
            subexpr
        } else {
            expr_id
        }
    }

    /// Unwraps a predefined expression, if there is one.
    pub fn unwrap_predefined_ident(&self, mut expr_id: CExprId) -> CExprId {
        expr_id = self.resolve_extension(self.unwrap_parens(expr_id));

        if let CExprKind::Predefined(_, subexpr) = self.index_unwrap_parens(expr_id).kind {
            subexpr
        } else {
            expr_id
        }
    }

    /// Unwraps a constant expression, if there is one.
    pub fn unwrap_constant_expr(&self, expr_id: CExprId) -> CExprId {
        if let CExprKind::ConstantExpr(_, subexpr, _) = self[expr_id].kind {
            subexpr
        } else {
            expr_id
        }
    }

    /// Unwraps the underlying expression beneath any casts.
    pub fn unwrap_cast_expr(&self, mut expr_id: CExprId) -> CExprId {
        while let CExprKind::Paren(_, subexpr)
        | CExprKind::ImplicitCast(_, subexpr, _, _, _)
        | CExprKind::ExplicitCast(_, subexpr, _, _, _) = self[expr_id].kind
        {
            expr_id = subexpr;
        }

        expr_id
    }

    /// Unwraps the underlying expression beneath any implicit casts.
    pub fn unwrap_implicit_cast_expr(&self, mut expr_id: CExprId) -> CExprId {
        while let CExprKind::ImplicitCast(_, subexpr, _, _, _) =
            self.index_unwrap_parens(expr_id).kind
        {
            expr_id = subexpr;
        }

        expr_id
    }

    /// Resolve true expression type, iterating through any casts and variable
    /// references.
    pub fn resolve_expr_type_id(&self, expr_id: CExprId) -> Option<(CExprId, CTypeId)> {
        let expr = &self[expr_id].kind;
        let mut ty = expr.get_type();
        use CExprKind::*;
        match expr {
            ImplicitCast(_, subexpr, _, _, _)
            | ExplicitCast(_, subexpr, _, _, _)
            | Paren(_, subexpr) => {
                return self.resolve_expr_type_id(*subexpr);
            }
            DeclRef(_, decl_id, _) => {
                let decl = self.index(*decl_id);
                use CDeclKind::*;
                match decl.kind {
                    Function { typ, .. } => {
                        ty = Some(self.resolve_type_id(typ));
                    }
                    Variable { typ, .. } | Typedef { typ, .. } => {
                        ty = Some(self.resolve_type_id(typ.ctype));
                    }
                    _ => {}
                }
            }
            _ => {}
        }
        ty.map(|ty| (expr_id, ty))
    }

    pub fn try_type_for_kind(&self, kind: &CTypeKind) -> Option<CTypeId> {
        self.c_types
            .iter()
            .find_map(|(id, k)| if kind == &k.kind { Some(*id) } else { None })
    }

    pub fn type_for_kind(&self, kind: &CTypeKind) -> CTypeId {
        self.try_type_for_kind(kind)
            .expect("could not find type for CTypeKind::{kind:?}")
    }

    pub fn resolve_type_id(&self, typ: CTypeId) -> CTypeId {
        use CTypeKind::*;
        let ty = match self.index(typ).kind {
            Attributed(ty, _) => ty.ctype,
            Elaborated(ty) => ty,
            Decayed(ty) => ty,
            TypeOf(ty) => ty,
            Paren(ty) => ty,
            Typedef(decl) => match self.index(decl).kind {
                CDeclKind::Typedef { typ: ty, .. } => ty.ctype,
                _ => panic!("Typedef decl did not point to a typedef"),
            },
            Auto(ty) => ty,
            _ => return typ,
        };
        self.resolve_type_id(ty)
    }

    pub fn resolve_type(&self, typ: CTypeId) -> &CType {
        let resolved_typ_id = self.resolve_type_id(typ);
        self.index(resolved_typ_id)
    }

    pub fn resolve_type_id_no_typedef(&self, typ: CTypeId) -> CTypeId {
        use CTypeKind::*;
        let ty = match self.index(typ).kind {
            Attributed(ty, _) => ty.ctype,
            Elaborated(ty) => ty,
            Decayed(ty) => ty,
            TypeOf(ty) => ty,
            Paren(ty) => ty,
            Auto(ty) => ty,
            _ => return typ,
        };
        self.resolve_type_id_no_typedef(ty)
    }

    pub fn resolve_type_no_typedef(&self, typ: CTypeId) -> &CType {
        let resolved_typ_id = self.resolve_type_id_no_typedef(typ);
        self.index(resolved_typ_id)
    }

    /// Returns whether `qual_type_id1` and `qual_type_id2` describe the same type with the same
    /// qualifiers. `resolver` is called on every `CTypeId` before recursing.
    pub(crate) fn qual_types_eq(
        &self,
        qual_type_id1: CQualTypeId,
        qual_type_id2: CQualTypeId,
        resolver: &impl Fn(&Self, CTypeId) -> CTypeId,
    ) -> bool {
        qual_type_id1.qualifiers == qual_type_id2.qualifiers
            && self.types_eq(qual_type_id1.ctype, qual_type_id2.ctype, resolver)
    }

    /// Returns whether `type_id1` and `type_id2` describe the same type.
    /// `resolver` is called on every `CTypeId` before recursing.
    pub(crate) fn types_eq(
        &self,
        mut type_id1: CTypeId,
        mut type_id2: CTypeId,
        resolver: &impl Fn(&Self, CTypeId) -> CTypeId,
    ) -> bool {
        if type_id1 == type_id2 {
            return true;
        }

        type_id1 = resolver(self, type_id1);
        type_id2 = resolver(self, type_id2);
        type_id1 == type_id2
            || self.type_kinds_eq(&self[type_id1].kind, &self[type_id2].kind, resolver)
    }

    /// Returns whether `kind1` and `kind2` describe the same type.
    /// `resolver` is called on every `CTypeId` before recursing.
    pub(crate) fn type_kinds_eq(
        &self,
        kind1: &CTypeKind,
        kind2: &CTypeKind,
        resolver: &impl Fn(&Self, CTypeId) -> CTypeId,
    ) -> bool {
        use CTypeKind::*;

        match (kind1, kind2) {
            (Void, Void)
            | (Bool, Bool)
            | (SChar, SChar)
            | (Short, Short)
            | (Int, Int)
            | (Long, Long)
            | (LongLong, LongLong)
            | (Int8, Int8)
            | (Int16, Int16)
            | (Int32, Int32)
            | (Int64, Int64)
            | (Int128, Int128)
            | (IntPtr, IntPtr)
            | (IntMax, IntMax)
            | (SSize, SSize)
            | (UChar, UChar)
            | (UShort, UShort)
            | (UInt, UInt)
            | (ULong, ULong)
            | (ULongLong, ULongLong)
            | (UInt8, UInt8)
            | (UInt16, UInt16)
            | (UInt32, UInt32)
            | (UInt64, UInt64)
            | (UInt128, UInt128)
            | (UIntPtr, UIntPtr)
            | (UIntMax, UIntMax)
            | (Size, Size)
            | (Char, Char)
            | (WChar, WChar)
            | (PtrDiff, PtrDiff)
            | (Half, Half)
            | (BFloat16, BFloat16)
            | (Float, Float)
            | (Double, Double)
            | (LongDouble, LongDouble)
            | (Float128, Float128)
            | (BuiltinFn, BuiltinFn)
            | (UnhandledSveType, UnhandledSveType) => true,

            (Enum(decl_id1), Enum(decl_id2))
            | (Struct(decl_id1), Struct(decl_id2))
            | (Typedef(decl_id1), Typedef(decl_id2))
            | (Union(decl_id1), Union(decl_id2)) => decl_id1 == decl_id2,

            (Auto(type_id1), Auto(type_id2))
            | (Complex(type_id1), Complex(type_id2))
            | (Decayed(type_id1), Decayed(type_id2))
            | (Elaborated(type_id1), Elaborated(type_id2))
            | (Paren(type_id1), Paren(type_id2))
            | (TypeOf(type_id1), TypeOf(type_id2))
            | (IncompleteArray(type_id1), IncompleteArray(type_id2)) => {
                self.types_eq(*type_id1, *type_id2, resolver)
            }

            (Atomic(type_id1), Atomic(type_id2))
            | (BlockPointer(type_id1), BlockPointer(type_id2))
            | (Pointer(type_id1), Pointer(type_id2))
            | (Reference(type_id1), Reference(type_id2)) => {
                self.qual_types_eq(*type_id1, *type_id2, resolver)
            }

            (ConstantArray(type_id1, len1), ConstantArray(type_id2, len2)) => {
                self.types_eq(*type_id1, *type_id2, resolver) && len1 == len2
            }

            (VariableArray(type_id1, expr_id1), VariableArray(type_id2, expr_id2)) => {
                self.types_eq(*type_id1, *type_id2, resolver) && expr_id1 == expr_id2
            }

            (Vector(type_id1, len1), Vector(type_id2, len2)) => {
                self.qual_types_eq(*type_id1, *type_id2, resolver) && len1 == len2
            }

            (
                Function(
                    result_type_id1,
                    ref argument_type_ids1,
                    is_variable_argument1,
                    is_noreturn1,
                    has_prototype1,
                ),
                Function(
                    result_type_id2,
                    ref argument_type_ids2,
                    is_variable_argument2,
                    is_noreturn2,
                    has_prototype2,
                ),
            ) => {
                self.qual_types_eq(*result_type_id1, *result_type_id2, resolver)
                    && argument_type_ids1.len() == argument_type_ids2.len()
                    && argument_type_ids1
                        .iter()
                        .zip(argument_type_ids2.iter())
                        .all(|(&type_id1, &type_id2)| {
                            self.qual_types_eq(type_id1, type_id2, resolver)
                        })
                    && is_variable_argument1 == is_variable_argument2
                    && is_noreturn1 == is_noreturn2
                    && has_prototype1 == has_prototype2
            }

            (Attributed(type_id1, ref attribute1), Attributed(type_id2, ref attribute2)) => {
                self.qual_types_eq(*type_id1, *type_id2, resolver) && attribute1 == attribute2
            }

            (TypeOfExpr(expr_id1), TypeOfExpr(expr_id2)) => expr_id1 == expr_id2,

            _ => false,
        }
    }

    pub(crate) fn type_kind_has_replaced(
        &self,
        replacement_kind: &CTypeKind,
        original_kind: &CTypeKind,
    ) -> bool {
        self.replaced_type_kinds
            .get(replacement_kind)
            .is_some_and(|kind| kind == original_kind)
    }

    /// Extract decl of referenced function.
    /// Looks for ImplicitCast(FunctionToPointerDecay, DeclRef(function_decl))
    pub fn fn_declref_decl(&self, func_expr: CExprId) -> Option<&CDeclKind> {
        use CastKind::FunctionToPointerDecay;
        if let CExprKind::ImplicitCast(_, fexp, FunctionToPointerDecay, _, _) =
            self.index_unwrap_parens(func_expr).kind
        {
            if let CExprKind::DeclRef(_ty, decl_id, _rv) = &self.index_unwrap_parens(fexp).kind {
                let decl = &self.index(*decl_id).kind;
                assert!(matches!(decl, CDeclKind::Function { .. }));
                return Some(decl);
            }
        }
        None
    }

    /// Return the list of types for a list of declared function parameters.
    ///
    /// Returns `None` if one of the parameters is not a `CDeclKind::Variable`, e.g. if it was not a
    /// function parameter but actually some other kind of declaration.
    pub fn tys_of_params(&self, parameters: &[CDeclId]) -> Option<Vec<CQualTypeId>> {
        parameters
            .iter()
            .map(|p| match self.index(*p).kind {
                CDeclKind::Variable { typ, .. } => Some(CQualTypeId::new(typ.ctype)),
                _ => None,
            })
            .collect()
    }

    /// Return the most precise possible CTypeKind for the given function declaration.
    /// Specifically, ensures that arguments' types are not resolved to underlying types if they were
    /// declared as typedefs, but returned as those typedefs.
    ///
    /// The passed CDeclId must refer to a function declaration.
    pub fn fn_decl_ty_with_declared_args(&self, func_decl: &CDeclKind) -> CTypeKind {
        if let CDeclKind::Function {
            typ, parameters, ..
        } = func_decl
        {
            let typ = self.resolve_type_id(*typ);
            let decl_arg_tys = self.tys_of_params(parameters).unwrap();
            let typ_kind = &self[typ].kind;
            if let &CTypeKind::Function(ret, ref _arg_tys, a, b, c) = typ_kind {
                return CTypeKind::Function(ret, decl_arg_tys, a, b, c);
            }
            panic!("expected {typ:?} to be CTypeKind::Function, but it was {typ_kind:?}")
        }
        panic!("expected a CDeclKind::Function, but passed {func_decl:?}")
    }

    /// Return the id of the most precise possible type for the function referenced by the given
    /// expression, if any.
    pub fn fn_declref_ty_with_declared_args(&self, func_expr: CExprId) -> Option<CQualTypeId> {
        if let Some(func_decl @ CDeclKind::Function { .. }) = self.fn_declref_decl(func_expr) {
            let kind_with_declared_args = self.fn_decl_ty_with_declared_args(func_decl);
            let specific_typ = self.type_for_kind(&kind_with_declared_args);
            return Some(CQualTypeId::new(specific_typ));
        }
        None
    }

    /// Pessimistically try to check if an expression has side effects. If it does, or we can't tell
    /// that it doesn't, return `false`.
    pub fn is_expr_pure(&self, expr: CExprId) -> bool {
        use CExprKind::*;
        let pure = |expr| self.is_expr_pure(expr);
        match self[expr].kind {
            BadExpr |
            ShuffleVector(..) |
            ConvertVector(..) |
            Call(..) |
            Unary(_, CUnOp::PreIncrement, _, _) |
            Unary(_, CUnOp::PostIncrement, _, _) |
            Unary(_, CUnOp::PreDecrement, _, _) |
            Unary(_, CUnOp::PostDecrement, _, _) |
            Binary(_, CBinOp::Assign, _, _, _, _) |
            InitList { .. } |
            ImplicitValueInit { .. } |
            Predefined(..) |
            Statements(..) | // TODO: more precision
            VAArg(..) |
            Atomic{..} => false,

            Literal(_, _) |
            DeclRef(_, _, _) |
            UnaryType(_, _, _, _) |
            OffsetOf(..) |
            ConstantExpr(..) => true,

            DesignatedInitExpr(_,_,e) |
            ImplicitCast(_, e, _, _, _) |
            ExplicitCast(_, e, _, _, _) |
            Member(_, e, _, _, _) |
            Paren(_, e) |
            CompoundLiteral(_, e) |
            ImaginaryLiteral(_, e) |
            Unary(_, _, e, _) => pure(e),

            Binary(_, op, _, _, _, _) if op.underlying_assignment().is_some() => false,
            Binary(_, _, lhs, rhs, _, _) => pure(lhs) && pure(rhs),

            ArraySubscript(_, lhs, rhs, _) => pure(lhs) && pure(rhs),
            Conditional(_, c, lhs, rhs) => pure(c) && pure(lhs) && pure(rhs),
            BinaryConditional(_, c, rhs) => pure(c) && pure(rhs),
            Choose(_, c, lhs, rhs, _) => pure(c) && pure(lhs) && pure(rhs),
        }
    }

    /// Pessimistically try to check if an expression doesn't return.
    /// If it does, or we can't tell that it doesn't, return `false`.
    pub fn expr_diverges(&self, expr_id: CExprId) -> bool {
        let func_id = match self.index_unwrap_parens(expr_id).kind {
            CExprKind::Call(_, func_id, _) => func_id,
            _ => return false,
        };

        let type_id = match self.index_unwrap_parens(func_id).kind.get_type() {
            None => return false,
            Some(t) => t,
        };
        let pointed_id = match self.index(type_id).kind {
            CTypeKind::Pointer(pointer_qualtype) => pointer_qualtype.ctype,
            _ => return false,
        };

        match self.index(pointed_id).kind {
            CTypeKind::Function(_, _, _, no_return, _) => no_return,
            _ => false,
        }
    }

    /// Pessimistically try to check if an expression is `const`.
    /// If it's not, or we can't tell if it is, return `false`.
    ///
    /// This should be a top-down, pessimistic/conservative analysis.
    pub fn is_const_expr(&self, expr: CExprId) -> bool {
        let is_const = |expr| self.is_const_expr(expr);

        use CExprKind::*;
        match self[expr].kind {
            // A literal is always `const`.
            Literal(_, _) => true,
            // Unary ops should be `const`.
            // TODO handle `f128` or use the primitive type.
            Unary(_, _, expr, _) => is_const(expr),
            // Not sure what a `None` `CExprId` means here
            // or how to detect a `sizeof` of a VLA, which is non-`const`,
            // although it seems we don't handle `sizeof(VLAs)`
            // correctly in macros elsewhere already.
            UnaryType(_, _, expr, _) => expr.map_or(true, is_const),
            // Not sure what a `OffsetOfKind::Variable` means.
            OffsetOf(_, _) => true,
            // `ptr::offset` (ptr `CBinOp::Add`) was `const` stabilized in `1.61.0`.
            // `ptr::offset_from` (ptr `CBinOp::Subtract`) was `const` stabilized in `1.65.0`.
            // TODO `f128` is not yet handled, as we should eventually
            // switch to the (currently unstable) `f128` primitive type (#1262).
            Binary(_, _, lhs, rhs, _, _) => is_const(lhs) && is_const(rhs),
            // `as` casts are always `const`.
            ImplicitCast(_, expr, _, _, _) => is_const(expr),
            // `as` casts are always `const`.
            // TODO This is `const`, although there's a bug #853.
            ExplicitCast(_, expr, _, _, _) => is_const(expr),
            // This is used in `const` locations like `match` patterns and array lengths, so it must be `const`.
            ConstantExpr(_, _, _) => true,
            // A reference in an already otherwise `const` context should be `const` itself.
            DeclRef(_, _, _) => true,
            Call(_, fn_expr, ref args) => {
                let is_const_fn = false; // TODO detect which `fn`s are `const`.
                is_const(fn_expr) && args.iter().copied().all(is_const) && is_const_fn
            }
            Member(_, expr, _, _, _) => is_const(expr),
            ArraySubscript(_, array, index, _) => is_const(array) && is_const(index),
            Conditional(_, cond, if_true, if_false) => {
                is_const(cond) && is_const(if_true) && is_const(if_false)
            }
            BinaryConditional(_, cond, if_false) => is_const(cond) && is_const(if_false),
            InitList(_, ref inits, _, _) => inits.iter().copied().all(is_const),
            ImplicitValueInit(_) => true,
            Paren(_, expr) => is_const(expr),
            CompoundLiteral(_, expr) => is_const(expr),
            ImaginaryLiteral(_, expr) => is_const(expr),
            Predefined(_, expr) => is_const(expr),
            Statements(_, stmt) => self.is_const_stmt(stmt),
            VAArg(_, expr) => is_const(expr),
            // SIMD is not yet `const` in Rust.
            ShuffleVector(_, _) | ConvertVector(_, _) => false,
            DesignatedInitExpr(_, _, expr) => is_const(expr),
            Choose(_, cond, if_true, if_false, _) => {
                is_const(cond) && is_const(if_true) && is_const(if_false)
            }
            // Atomics are not yet `const` in Rust.
            Atomic { .. } => false,
            BadExpr => false,
        }
    }

    pub fn is_const_stmt(&self, stmt: CStmtId) -> bool {
        let is_const = |stmt| self.is_const_stmt(stmt);
        let is_const_expr = |expr| self.is_const_expr(expr);

        use CStmtKind::*;
        match self[stmt].kind {
            Case(expr, stmt, _const_expr) => is_const_expr(expr) && is_const(stmt),
            Default(stmt) => is_const(stmt),
            Compound(ref stmts) => stmts.iter().copied().all(is_const),
            Expr(expr) => is_const_expr(expr),
            Empty => true,
            If {
                scrutinee,
                true_variant,
                false_variant,
            } => {
                is_const_expr(scrutinee)
                    && is_const(true_variant)
                    && false_variant.map_or(true, is_const)
            }
            Switch { scrutinee, body } => is_const_expr(scrutinee) && is_const(body),
            While { condition, body } => is_const_expr(condition) && is_const(body),
            DoWhile { body, condition } => is_const(body) && is_const_expr(condition),
            ForLoop {
                init,
                condition,
                increment,
                body,
            } => {
                init.map_or(true, is_const)
                    && condition.map_or(true, is_const_expr)
                    && increment.map_or(true, is_const_expr)
                    && is_const(body)
            }
            Break => true,
            Continue => true,
            Return(expr) => expr.map_or(true, is_const_expr),
            Decls(ref _decls) => true,
            Asm { .. } => false,
            Attributed {
                attributes: _,
                substatement,
            } => is_const(substatement),
            // `goto`s are tricky, because they can be non-local
            // and jump out of the context of the macro.
            // A `goto` and its labels are `const` if the whole state machine
            // we compile to has all `const` statements,
            // but determining what that is exactly is trickier,
            // and might depend on the context in which the macro is used.
            // This is probably fairly uncommon, so we just assume it's not `const` for now.
            // Note that in C, labels are for `goto`s.
            // There are no labeled `break`s and `continue`s.
            Label(_stmt) => false,
            Goto(_label) => false,
            BadStmt => false,
        }
    }

    fn replace_pullback_kinds(&mut self) {
        let mut replacements: HashMap<CDeclId, CDecl> = HashMap::new();
        let mut replaced_type_kinds: HashMap<CTypeKind, CTypeKind> = HashMap::new();

        for (&decl_id, decl) in self.iter_decls() {
            let CDeclKind::Typedef {
                ref name,
                mut typ,
                is_implicit,
                ref target_dependent_macro,
            } = decl.kind
            else {
                continue;
            };

            let mut new_type_kind = None;

            fn type_kind_for_macro_name(macro_name: &str) -> Option<CTypeKind> {
                Some(match macro_name {
                    // Match names in the order Clang defines them.
                    "__INTMAX_TYPE__" => CTypeKind::IntMax,
                    "__UINTMAX_TYPE__" => CTypeKind::UIntMax,
                    "__PTRDIFF_TYPE__" => CTypeKind::PtrDiff,
                    "__INTPTR_TYPE__" => CTypeKind::IntPtr,
                    "__SIZE_TYPE__" => CTypeKind::Size,
                    "__WCHAR_TYPE__" => CTypeKind::WChar,
                    // __WINT_TYPE__ is defined by Clang but has no obvious translation
                    // __CHARn_TYPE__ for n ∈ {8, 16, 32} also lack obvious translation
                    "__UINTPTR_TYPE__" => CTypeKind::UIntPtr,
                    _ => {
                        log::debug!("Unknown target-dependent macro {macro_name}!");
                        return None;
                    }
                })
            }

            fn is_candidate_header(file_name: &OsStr, typedef_name: &str) -> bool {
                file_name == "stdint.h"
                    || file_name == "types.h"
                    // glibc also declares `ssize_t` in these headers; whichever
                    // header a TU includes first provides the typedef.
                    || ((file_name == "stdio.h" || file_name == "unistd.h")
                        && typedef_name == "ssize_t")
                    || file_name
                        .to_str()
                        .map(|s| s.starts_with("__stddef_"))
                        .unwrap_or(false)
                    // for macos
                    || file_name == "_types.h"
                    || file_name
                        .to_str()
                        .map(|s| s.starts_with("_int") || s.starts_with("_uint"))
                        .unwrap_or(false)
            }

            // Other fixed-size types are defined without special compiler involvement, by
            // standard headers and their transitive includes. In these contexts, we
            // recognize these typedefs by the name of the typedef type.
            let type_kind_for_typedef_name =
                |loc: &SrcSpan, typedef_name: &str| -> Option<CTypeKind> {
                    let file_name = self
                        .files
                        .get(self.file_map[loc.fileid as usize])
                        .and_then(|file| file.path.as_ref())
                        .and_then(|path| path.file_name());

                    if file_name.map_or(true, |file| !is_candidate_header(file, typedef_name)) {
                        return None;
                    }

                    Some(match typedef_name {
                        "intmax_t" => CTypeKind::IntMax,
                        "uintmax_t" => CTypeKind::UIntMax,
                        "intptr_t" => CTypeKind::IntPtr,
                        "uintptr_t" => CTypeKind::UIntPtr,
                        // unlike `size_t`, `ssize_t` does not have a clang-provided `#define`.
                        "ssize_t" => CTypeKind::SSize,
                        // macOS defines `ssize_t` from `__darwin_ssize_t` in many headers,
                        // so we should handle `__darwin_ssize_t` itself.
                        "__darwin_ssize_t" => CTypeKind::SSize,
                        "__uint8_t" => CTypeKind::UInt8,
                        "__uint16_t" => CTypeKind::UInt16,
                        "__uint32_t" => CTypeKind::UInt32,
                        "__uint64_t" => CTypeKind::UInt64,
                        "__uint128_t" => CTypeKind::UInt128,
                        "__int8_t" => CTypeKind::Int8,
                        "__int16_t" => CTypeKind::Int16,
                        "__int32_t" => CTypeKind::Int32,
                        "__int64_t" => CTypeKind::Int64,
                        "__int128_t" => CTypeKind::Int128,
                        // macOS stdint.h typedefs [u]intN_t directly:
                        "int8_t" => CTypeKind::Int8,
                        "int16_t" => CTypeKind::Int16,
                        "int32_t" => CTypeKind::Int32,
                        "int64_t" => CTypeKind::Int64,
                        "uint8_t" => CTypeKind::UInt8,
                        "uint16_t" => CTypeKind::UInt16,
                        "uint32_t" => CTypeKind::UInt32,
                        "uint64_t" => CTypeKind::UInt64,
                        _ => {
                            log::debug!("Unknown fixed-size type typedef {name}!");
                            return None;
                        }
                    })
                };

            if let Some(kind) = target_dependent_macro
                .as_deref()
                .and_then(type_kind_for_macro_name)
            {
                new_type_kind = Some(kind);
            } else if let Some(kind) = decl
                .loc
                .as_ref()
                .and_then(|loc| type_kind_for_typedef_name(loc, name))
            {
                new_type_kind = Some(kind);
            }

            if let Some(kind) = new_type_kind {
                log::trace!("Selected kind {kind} for typedef {name}");
                let new_type_id = CQualTypeId::new(self.type_for_kind(&kind));

                use std::collections::hash_map::Entry;
                let old_type_kind = self.resolve_type(typ.ctype).kind.clone();
                match replaced_type_kinds.entry(kind) {
                    Entry::Occupied(entry) => {
                        assert_eq!(*entry.into_mut(), old_type_kind);
                    }
                    Entry::Vacant(entry) => {
                        entry.insert(old_type_kind);
                    }
                }

                typ = new_type_id;
            }

            let new_typedef_kind = CDeclKind::Typedef {
                name: name.clone(),
                typ,
                is_implicit,
                target_dependent_macro: target_dependent_macro.clone(),
            };
            replacements.insert(decl_id, decl.with_kind(new_typedef_kind));
        }

        for (decl_id, decl) in replacements {
            self.c_decls[&decl_id] = decl;
        }

        self.replaced_type_kinds = replaced_type_kinds;
    }

    /// Eliminates typedefs in various ways. Currently does the following:
    /// - Typedefs that resolve to one of `PULLBACK_KINDS` will point directly to the target type,
    ///   without intermediate (compiler-internal) typedefs if there are any.
    /// - Typedefs that point to structs, unions or enums that have no name, or the same name as
    ///   the typedef, are stored in `prenamed_decls` so they can be skipped later.
    pub fn bypass_typedefs(&mut self) {
        let mut replacements: HashMap<CDeclId, CDecl> = HashMap::new();
        let mut prenamed_decls: IndexMap<CDeclId, CDeclId> = IndexMap::new();

        for (&decl_id, decl) in self.iter_decls() {
            let CDeclKind::Typedef {
                ref name,
                typ,
                is_implicit,
                ref target_dependent_macro,
            } = decl.kind
            else {
                continue;
            };
            let resolved_type_id = self.resolve_type_id(typ.ctype);
            let resolved_type_kind = &self[resolved_type_id].kind;

            if CTypeKind::PULLBACK_KINDS.contains(resolved_type_kind)
                && name == resolved_type_kind.as_str()
            {
                // If the typedef resolves to a portable type, and its name matches the
                // expected name, then replace its definition to directly target the type,
                // bypassing any intermediate typedefs.
                let kind = CDeclKind::Typedef {
                    name: name.clone(),
                    typ: typ.with_ctype(resolved_type_id),
                    is_implicit,
                    target_dependent_macro: target_dependent_macro.clone(),
                };
                replacements.insert(decl_id, decl.with_kind(kind));
            } else if let Some(subdecl_id) = resolved_type_kind.as_underlying_decl() {
                use CDeclKind::*;

                // Identifies typedefs that name unnamed types.
                // Later, the two declarations can be collapsed into a single name and declaration,
                // eliminating the typedef altogether.
                let is_unnamed = match self[subdecl_id].kind {
                    Struct { name: None, .. }
                    | Union { name: None, .. }
                    | Enum { name: None, .. } => true,

                    // Detect case where typedef and struct share the same name.
                    // In this case the purpose of the typedef was simply to eliminate
                    // the need for the 'struct' tag when referring to the type name.
                    Struct {
                        name: Some(ref target_name),
                        ..
                    }
                    | Union {
                        name: Some(ref target_name),
                        ..
                    }
                    | Enum {
                        name: Some(ref target_name),
                        ..
                    } => name == target_name,

                    _ => false,
                };

                if is_unnamed
                    && !prenamed_decls
                        .values()
                        .any(|decl_id| *decl_id == subdecl_id)
                {
                    prenamed_decls.insert(decl_id, subdecl_id);
                }
            }
        }

        for (decl_id, decl) in replacements {
            self.c_decls[&decl_id] = decl;
        }

        self.prenamed_decls = prenamed_decls;
    }

    pub fn prune_unwanted_items(&mut self, want_unused_functions: bool) {
        // Starting from a set of root declarations, walk each one to find declarations it
        // depends on. Then walk each of those, recursively.

        // Declarations we still need to walk.  Everything in here is also in `wanted`.
        let mut to_walk: Vec<CDeclId> = Vec::new();
        // Items accessible from a root.
        let mut wanted_decls: HashSet<CDeclId> = HashSet::new();
        let mut wanted_exprs: HashSet<CExprId> = HashSet::new();

        // Mark all the roots as wanted.  Roots are all top-level functions and variables that might
        // be visible from another compilation unit.
        //
        // In addition, mark any other (unused) function wanted if configured.
        for &decl_id in &self.c_decls_top {
            let decl = self.index(decl_id);
            use CDeclKind::*;
            let is_wanted = match decl.kind {
                Function {
                    body: Some(_),
                    is_global: true,
                    is_inline,
                    is_inline_externally_visible,
                    ..
                    // Depending on the C specification and dialect, an inlined function
                    // may be externally visible. We rely on clang to determine visibility.
                } if !is_inline || is_inline_externally_visible => true,
                Function {
                    body: Some(_),
                    ..
                } if want_unused_functions => true,
                Variable {
                    is_defn: true,
                    is_externally_visible: true,
                    ..
                } => true,
                Variable { ref attrs, .. } | Function { ref attrs, .. }
                    if attrs.contains(&Attribute::Used) => true,
                _ => false,
            };

            if is_wanted {
                to_walk.push(decl_id);
                wanted_decls.insert(decl_id);
            }
        }

        // Add all referenced macros to the set of wanted decls
        // wanted.extend(self.macro_expansions.values().flatten());

        while let Some(enclosing_decl_id) = to_walk.pop() {
            for some_id in DFNodes::new(self, SomeId::Decl(enclosing_decl_id)) {
                use SomeId::*;
                match some_id {
                    Type(type_id) => {
                        if let CTypeKind::Elaborated(decl_type_id) = self.c_types[&type_id].kind {
                            // This is a reference to a previously declared type.  If we look
                            // through it we should(?) get something that looks like a declaration,
                            // which we can mark as wanted.
                            let decl_id = self.c_types[&decl_type_id]
                                .kind
                                .as_decl_or_typedef()
                                .expect("target of CTypeKind::Elaborated isn't a decl?");
                            if wanted_decls.insert(decl_id) {
                                to_walk.push(decl_id);
                            }
                        } else {
                            // For everything else (including `Struct` etc.), DFNodes will walk the
                            // corresponding declaration.
                        }
                    }

                    Expr(expr_id) => {
                        wanted_exprs.insert(expr_id);

                        let expr = self.index_unwrap_parens(expr_id);
                        if let Some(macs) = self.macro_invocations.get(&expr_id) {
                            for info in macs {
                                if wanted_decls.insert(info.macro_id) {
                                    to_walk.push(info.macro_id);
                                }
                            }
                        }
                        if let CExprKind::DeclRef(_, decl_id, _) = &expr.kind {
                            if wanted_decls.insert(*decl_id) {
                                to_walk.push(*decl_id);
                            }
                        }
                    }

                    Decl(decl_id) => {
                        if wanted_decls.insert(decl_id) {
                            to_walk.push(decl_id);
                        }

                        if let CDeclKind::EnumConstant { .. } = self.c_decls[&decl_id].kind {
                            // Special case for enums.  The enum constant is used, so the whole
                            // enum is also used.
                            let parent_id = self.parents[&decl_id];
                            if wanted_decls.insert(parent_id) {
                                to_walk.push(parent_id);
                            }
                        }

                        // `__attribute__((cleanup(func)))` references its cleanup
                        // function through the attribute payload, not via a
                        // DeclRef the traversal would otherwise see, so mark it
                        // here.
                        if let CDeclKind::Variable { ref attrs, .. } = self.c_decls[&decl_id].kind {
                            for attr in attrs {
                                if let Attribute::Cleanup(fn_id) = attr {
                                    if wanted_decls.insert(*fn_id) {
                                        to_walk.push(*fn_id);
                                    }
                                }
                            }
                        }
                    }

                    // Stmts can include decls, but we'll see the DeclId itself in a later
                    // iteration.
                    Stmt(_) => {}
                }
            }
        }

        // Prune anything that isn't considered live
        self.c_decls
            .retain(|&decl_id, _| wanted_decls.contains(&decl_id));
        self.c_exprs
            .retain(|&expr_id, _| wanted_exprs.contains(&expr_id));

        // Remove references to removed items that are held elsewhere.
        self.c_decls_top.retain(|x| self.c_decls.contains_key(x));
        self.prenamed_decls
            .retain(|x, _| self.c_decls.contains_key(x));
        self.macro_invocations
            .retain(|&expr_id, _| self.c_exprs.contains_key(&expr_id));
        self.macro_expansions.retain(|_, infos| {
            infos.retain(|info| self.c_exprs.contains_key(&info.expr_id));
            !infos.is_empty()
        });

        if let Some(main_id) = self.c_main {
            if !self.c_decls.contains_key(&main_id) {
                self.c_main = None;
            }
        }
    }

    /// Overrides the result types of certain expressions to one of the `PULLBACK_KINDS` where
    /// appropriate. Then bubbles those types up to the parent expressions.
    ///
    /// This pass is necessary because we reify some typedef types (such as `size_t`) into their own
    /// distinct Rust types. As such, we need to make sure we know the exact type to generate when
    /// we translate an expr, not just its resolved type (looking through typedefs).
    ///
    /// Additionally, in Clang 15 and below, the Clang AST resolves typedefs in the expression type
    /// of unary and binary expressions. For example, a BinaryExpr node adding two `size_t`
    /// expressions will be given an `unsigned long` type rather than the `size_t` typedef type.
    /// This behavior changed in Clang 16. This method adjusts AST node types to match those
    /// produced by Clang 16 and newer.
    pub fn override_expr_types(&mut self) {
        struct OverrideExprTypes<'a> {
            ast_context: &'a mut TypedAstContext,
        }

        impl<'a> NodeVisitor for OverrideExprTypes<'a> {
            fn children(&mut self, id: SomeId) -> Vec<SomeId> {
                immediate_children_all_types(self.ast_context, id)
            }

            fn post(&mut self, id: SomeId) {
                let e = match id {
                    SomeId::Expr(e) => e,
                    _ => return,
                };

                let new_ty = match self.ast_context[e].kind {
                    CExprKind::Conditional(_ty, _cond, lhs, rhs) => {
                        let lhs_type_id =
                            self.ast_context.c_exprs[&lhs].kind.get_qual_type().unwrap();
                        let rhs_type_id =
                            self.ast_context.c_exprs[&rhs].kind.get_qual_type().unwrap();

                        let lhs_resolved_ty = self.ast_context.resolve_type(lhs_type_id.ctype);
                        let rhs_resolved_ty = self.ast_context.resolve_type(rhs_type_id.ctype);

                        if CTypeKind::PULLBACK_KINDS.contains(&lhs_resolved_ty.kind) {
                            Some(lhs_type_id)
                        } else if CTypeKind::PULLBACK_KINDS.contains(&rhs_resolved_ty.kind) {
                            Some(rhs_type_id)
                        } else {
                            None
                        }
                    }
                    CExprKind::Binary(_ty, op, lhs, rhs, _, _) => {
                        let rhs_type_id =
                            self.ast_context.c_exprs[&rhs].kind.get_qual_type().unwrap();
                        let lhs_kind = &self.ast_context.c_exprs[&lhs].kind;
                        let lhs_type_id = lhs_kind.get_qual_type().unwrap();

                        let lhs_type_kind = &self.ast_context.resolve_type(lhs_type_id.ctype).kind;
                        let rhs_type_kind = &self.ast_context.resolve_type(rhs_type_id.ctype).kind;

                        if op == CBinOp::Subtract
                            && lhs_type_kind.is_pointer()
                            && rhs_type_kind.is_pointer()
                        {
                            // Pointer difference operator should return `ptrdiff_t`.
                            let new_type_id = self.ast_context.type_for_kind(&CTypeKind::PtrDiff);
                            Some(CQualTypeId::new(new_type_id))
                        } else {
                            let neither_ptr =
                                !lhs_type_kind.is_pointer() && !rhs_type_kind.is_pointer();

                            if op.is_arithmetic() && neither_ptr {
                                struct Operand {
                                    type_id: CQualTypeId,
                                    is_complex: bool,
                                    is_pullback_kind: bool,
                                }

                                let operand = |type_id, type_kind: &CTypeKind| -> Operand {
                                    let real_type_id = type_kind.complex_real_type();
                                    let is_complex = real_type_id.is_some();
                                    let is_pullback_kind = CTypeKind::PULLBACK_KINDS.contains(
                                        real_type_id.map_or(type_kind, |type_id| {
                                            &self.ast_context.resolve_type(type_id).kind
                                        }),
                                    );

                                    Operand {
                                        type_id,
                                        is_complex,
                                        is_pullback_kind,
                                    }
                                };

                                let operands = [
                                    &operand(lhs_type_id, lhs_type_kind),
                                    &operand(rhs_type_id, rhs_type_kind),
                                ];

                                // For complex arithmetic, complex and real operands can be mixed,
                                // and the result will be `Complex` if at least one of the operands
                                // is `Complex`.
                                let is_complex_arithmetic =
                                    operands.iter().any(|operand| operand.is_complex);

                                let pullback_operand =
                                    match operands.map(|operand| operand.is_pullback_kind) {
                                        [true, true] => {
                                            // If both operands are pullback kinds, then we can
                                            // choose freely, so just pick the lhs. But if the rhs
                                            // is `Complex` and the lhs is not, then prefer the rhs.
                                            if operands[1].is_complex && !operands[0].is_complex {
                                                operands[1]
                                            } else {
                                                operands[0]
                                            }
                                        }
                                        [true, false] => operands[0],
                                        [false, true] => operands[1],
                                        [false, false] => return,
                                    };
                                let mut new_result_type_id = pullback_operand.type_id;

                                // If we are doing complex arithmetic, but the chosen operand is not
                                // complex itself, then we need to wrap it in a `Complex` ourselves.
                                if is_complex_arithmetic && !pullback_operand.is_complex {
                                    let real_type_id = new_result_type_id.ctype;
                                    let new_type_id = self
                                        .ast_context
                                        .try_type_for_kind(&CTypeKind::Complex(real_type_id))
                                        .unwrap_or_else(|| {
                                            // We are guaranteed to have a `Complex` version of all
                                            // pullback kinds, but that does not necessarily include
                                            // typedefs. If a type doesn't exist with the original
                                            // real type, resolve it.
                                            let real_type_id =
                                                self.ast_context.resolve_type_id(real_type_id);
                                            self.ast_context
                                                .type_for_kind(&CTypeKind::Complex(real_type_id))
                                        });
                                    new_result_type_id = new_type_id.into();
                                }

                                Some(new_result_type_id)
                            } else if op.is_bitwise() {
                                if CTypeKind::PULLBACK_KINDS.contains(lhs_type_kind) {
                                    Some(lhs_type_id)
                                } else {
                                    Some(rhs_type_id)
                                }
                            } else if op.is_bitshift() {
                                Some(lhs_type_id)
                            } else {
                                return;
                            }
                        }
                    }
                    CExprKind::Unary(_ty, op, e, _idk) => op.expected_result_type(
                        self.ast_context,
                        self.ast_context.c_exprs[&e].kind.get_qual_type().unwrap(),
                    ),
                    CExprKind::Call(result_type_id, callee_id, _) => {
                        let CExprKind::ImplicitCast(_, callee_id, CastKind::BuiltinFnToFnPtr, _, _) =
                            self.ast_context.index_unwrap_parens(callee_id).kind
                        else {
                            return;
                        };
                        let CExprKind::DeclRef(_, decl_id, _) =
                            self.ast_context.index_unwrap_parens(callee_id).kind
                        else {
                            return;
                        };
                        let CDeclKind::Function { ref name, .. } = self.ast_context[decl_id].kind
                        else {
                            return;
                        };

                        match name.as_str() {
                            "__builtin_object_size" => {
                                let type_id = self.ast_context.type_for_kind(&CTypeKind::Size);
                                Some(result_type_id.with_ctype(type_id))
                            }
                            _ => None,
                        }
                    }
                    CExprKind::Paren(_ty, e) => self.ast_context.c_exprs[&e].kind.get_qual_type(),
                    CExprKind::UnaryType(_, op, _, _) => {
                        // All of these `CUnTypeOp`s should return `size_t`.
                        let kind = match op {
                            CUnTypeOp::SizeOf => CTypeKind::Size,
                            CUnTypeOp::AlignOf => CTypeKind::Size,
                            CUnTypeOp::PreferredAlignOf => CTypeKind::Size,
                        };
                        let ty = self.ast_context.type_for_kind(&kind);
                        Some(CQualTypeId::new(ty))
                    }
                    _ => return,
                };
                let ty = self
                    .ast_context
                    .c_exprs
                    .get_mut(&e)
                    .and_then(|e| e.kind.get_qual_type_mut());
                if let (Some(ty), Some(new_ty)) = (ty, new_ty) {
                    *ty = new_ty;
                };
            }
        }

        for decl in self.c_decls_top.clone() {
            OverrideExprTypes { ast_context: self }.visit_tree(SomeId::Decl(decl));
        }
    }

    /// Sort the top-level declarations by file and source location
    /// so that we preserve the ordering of all declarations in each file.
    /// This preserves the order when we emit the converted declarations.
    pub fn sort_top_decls_for_emitting(&mut self) {
        let mut decls_top = mem::take(&mut self.c_decls_top);
        decls_top.sort_unstable_by_key(|&decl| self.cmp_located_include(self.index(decl)));
        self.c_decls_top = decls_top;
    }

    pub fn has_inner_struct_decl(&self, decl_id: CDeclId) -> bool {
        matches!(
            self.index(decl_id).kind,
            CDeclKind::Struct {
                manual_alignment: Some(_),
                ..
            }
        )
    }

    pub fn is_packed_struct_decl(&self, decl_id: CDeclId) -> bool {
        use CDeclKind::*;
        matches!(
            self.index(decl_id).kind,
            Struct {
                is_packed: true,
                ..
            } | Struct {
                max_field_alignment: Some(_),
                ..
            }
        )
    }

    pub fn is_aligned_struct_type(&self, typ: CTypeId) -> bool {
        if let Some(decl_id) = self.resolve_type(typ).kind.as_underlying_decl() {
            if let CDeclKind::Struct {
                manual_alignment: Some(_),
                ..
            } = self.index(decl_id).kind
            {
                return true;
            }
        }
        false
    }
}

impl CommentContext {
    pub fn empty() -> CommentContext {
        CommentContext {
            comments_by_file: HashMap::new(),
        }
    }

    /// Build a CommentContext from the comments in this `ast_context`
    pub fn new(ast_context: &mut TypedAstContext) -> CommentContext {
        let mut comments_by_file: HashMap<FileId, Vec<Located<String>>> = HashMap::new();

        // Group comments by their file
        for comment in &ast_context.comments {
            // Comments without a valid FileId are probably clang
            // compiler-internal definitions
            if let Some(file_id) = ast_context.file_id(comment) {
                comments_by_file
                    .entry(file_id)
                    .or_default()
                    .push(comment.clone());
            }
        }

        // Sort in REVERSE! Last element is the first in file source
        // ordering. This makes it easy to pop the next comment off.
        for comments in comments_by_file.values_mut() {
            for comment in comments.iter() {
                comment.loc.unwrap();
            }
            comments.sort_by_key(|comment| Reverse(ast_context.cmp_located_include(comment)));
        }

        let comments_by_file = comments_by_file
            .into_iter()
            .map(|(k, v)| (k, RefCell::new(v)))
            .collect();

        CommentContext { comments_by_file }
    }

    pub fn get_comments_before(&self, loc: SrcLoc, ctx: &TypedAstContext) -> Vec<String> {
        let file_id = ctx.file_map[loc.fileid as usize];
        let mut extracted_comments = vec![];
        let mut comments = match self.comments_by_file.get(&file_id) {
            None => return extracted_comments,
            Some(comments) => comments.borrow_mut(),
        };
        while !comments.is_empty() {
            let next_comment_loc = comments
                .last()
                .unwrap()
                .begin_loc()
                .expect("All comments must have a source location");

            let loc = ctx.cmp_loc_include(loc);
            let next_comment_loc = ctx.cmp_loc_include(next_comment_loc);
            if next_comment_loc >= loc {
                break;
            }

            extracted_comments.push(comments.pop().unwrap().kind);
        }
        extracted_comments
    }

    pub fn get_comments_before_located<T>(
        &self,
        located: &Located<T>,
        ctx: &TypedAstContext,
    ) -> Vec<String> {
        match located.begin_loc() {
            None => vec![],
            Some(loc) => self.get_comments_before(loc, ctx),
        }
    }

    pub fn peek_next_comment_on_line(
        &self,
        loc: SrcLoc,
        ctx: &TypedAstContext,
    ) -> Option<Located<String>> {
        let file_id = ctx.file_map[loc.fileid as usize];
        let comments = self.comments_by_file.get(&file_id)?.borrow();
        comments.last().and_then(|comment| {
            let next_comment_loc = comment
                .begin_loc()
                .expect("All comments must have a source location");
            if next_comment_loc.line != loc.line {
                None
            } else {
                Some(comment.clone())
            }
        })
    }

    /// Advance over the current comment in `file`
    pub fn advance_comment(&self, file: FileId) {
        if let Some(comments) = self.comments_by_file.get(&file) {
            let _ = comments.borrow_mut().pop();
        }
    }

    pub fn get_remaining_comments(&mut self, file_id: FileId) -> Vec<String> {
        match self.comments_by_file.remove(&file_id) {
            Some(comments) => comments.into_inner().into_iter().map(|c| c.kind).collect(),
            None => vec![],
        }
    }
}

impl Index<CTypeId> for TypedAstContext {
    type Output = CType;

    fn index(&self, index: CTypeId) -> &CType {
        match self.c_types.get(&index) {
            None => panic!("Could not find {:?} in TypedAstContext", index),
            Some(ty) => ty,
        }
    }
}

impl Index<CExprId> for TypedAstContext {
    type Output = CExpr;

    fn index(&self, index: CExprId) -> &CExpr {
        static BADEXPR: CExpr = Located {
            loc: None,
            kind: CExprKind::BadExpr,
        };
        self.c_exprs.get(&index).unwrap_or(&BADEXPR)
    }
}

impl Index<CDeclId> for TypedAstContext {
    type Output = CDecl;

    fn index(&self, index: CDeclId) -> &CDecl {
        match self.c_decls.get(&index) {
            None => panic!("Could not find {:?} in TypedAstContext", index),
            Some(ty) => ty,
        }
    }
}

impl Index<CStmtId> for TypedAstContext {
    type Output = CStmt;

    fn index(&self, index: CStmtId) -> &CStmt {
        match self.c_stmts.get(&index) {
            None => panic!("Could not find {:?} in TypedAstContext", index),
            Some(ty) => ty,
        }
    }
}

/// All of our AST types should have location information bundled with them
pub type CDecl = Located<CDeclKind>;
pub type CStmt = Located<CStmtKind>;
pub type CExpr = Located<CExprKind>;
pub type CType = Located<CTypeKind>;

#[derive(Debug, Clone)]
pub enum CDeclKind {
    // http://clang.llvm.org/doxygen/classclang_1_1FunctionDecl.html
    Function {
        is_global: bool,
        is_inline: bool,
        is_implicit: bool,
        is_extern: bool,
        is_inline_externally_visible: bool,
        typ: CFuncTypeId,
        name: String,
        parameters: Vec<CParamId>,
        body: Option<CStmtId>,
        attrs: IndexSet<Attribute>,
    },

    // http://clang.llvm.org/doxygen/classclang_1_1VarDecl.html
    Variable {
        has_static_duration: bool,
        has_thread_duration: bool,
        is_externally_visible: bool,
        is_defn: bool,
        ident: String,
        initializer: Option<CExprId>,
        typ: CQualTypeId,
        attrs: IndexSet<Attribute>,
    },

    // Enum (http://clang.llvm.org/doxygen/classclang_1_1EnumDecl.html)
    Enum {
        name: Option<String>,
        variants: Vec<CEnumConstantId>,
        underlying_type_id: Option<CQualTypeId>,
    },

    EnumConstant {
        name: String,
        value: ConstIntExpr,
    },

    // Typedef
    Typedef {
        name: String,
        typ: CQualTypeId,
        is_implicit: bool,
        target_dependent_macro: Option<String>,
    },

    // Struct
    Struct {
        name: Option<String>,
        fields: Option<Vec<CFieldId>>,
        is_packed: bool,
        manual_alignment: Option<u64>,
        max_field_alignment: Option<u64>,
        platform_byte_size: u64,
        platform_alignment: u64,
    },

    // Union
    Union {
        name: Option<String>,
        fields: Option<Vec<CFieldId>>,
        is_packed: bool,
    },

    // Field
    Field {
        name: String,
        typ: CQualTypeId,
        bitfield_width: Option<u64>,
        platform_bit_offset: u64,
        platform_type_bitwidth: u64,
        /// Manually specified alignment in bytes, e.g. from
        /// `__attribute__((aligned(N)))` on the field itself.
        manual_alignment: Option<u64>,
    },

    MacroObject {
        name: String,
        // replacements: Vec<CExprId>,
    },

    MacroFunction {
        name: String,
        params: Vec<String>,
        // replacements: Vec<CExprId>,
    },

    NonCanonicalDecl {
        canonical_decl: CDeclId,
    },

    StaticAssert {
        assert_expr: CExprId,
        message: Option<String>,
    },
}

impl CDeclKind {
    pub fn get_name(&self) -> Option<&String> {
        use CDeclKind::*;
        Some(match self {
            Function { name: i, .. } => i,
            Variable { ident: i, .. } => i,
            Typedef { name: i, .. } => i,
            EnumConstant { name: i, .. } => i,
            Enum { name: Some(i), .. } => i,
            Struct { name: Some(i), .. } => i,
            Union { name: Some(i), .. } => i,
            Field { name: i, .. } => i,
            MacroObject { name, .. } => name,
            _ => return None,
        })
    }
}

/// An OffsetOf Expr may or may not be a constant
#[derive(Debug, Clone)]
pub enum OffsetOfKind {
    /// An Integer Constant Expr
    Constant(u64),
    /// Contains more information to generate
    /// an offset_of! macro invocation
    /// Struct Type, Field Decl Id, Index Expr
    Variable(CQualTypeId, CDeclId, CExprId),
}

/// Represents an expression in C (6.5 Expressions)
///
/// This is modeled on Clang's APIs, so where documentation
/// is lacking here, look at Clang.
///
/// We've kept a qualified type on every node since Clang has this information available, and since
/// the semantics of translations of certain constructs often depend on the type of the things they
/// are given.
///
/// As per the C standard, qualifiers on types make sense only on lvalues.
#[derive(Debug, Clone)]
pub enum CExprKind {
    /// Literal.
    Literal(CQualTypeId, CLiteral),

    /// Unary operator.
    Unary(CQualTypeId, CUnOp, CExprId, LRValue),

    /// Unary type operator.
    UnaryType(CQualTypeId, CUnTypeOp, Option<CExprId>, CQualTypeId),

    /// `offsetof` expression.
    OffsetOf(CQualTypeId, OffsetOfKind),

    /// Binary operator.
    Binary(
        CQualTypeId,
        CBinOp,
        CExprId,
        CExprId,
        Option<CQualTypeId>,
        Option<CQualTypeId>,
    ),

    /// Implicit cast.
    ImplicitCast(CQualTypeId, CExprId, CastKind, Option<CFieldId>, LRValue),

    /// Explicit cast.
    ExplicitCast(CQualTypeId, CExprId, CastKind, Option<CFieldId>, LRValue),

    /// Constant context expression.
    ConstantExpr(CQualTypeId, CExprId, Option<ConstIntExpr>),

    /// Reference to a decl (a variable, for instance).
    // TODO: consider enforcing what types of declarations are allowed here
    DeclRef(CQualTypeId, CDeclId, LRValue),

    /// Function call.
    Call(CQualTypeId, CExprId, Vec<CExprId>),

    /// Member access.
    Member(CQualTypeId, CExprId, CDeclId, MemberKind, LRValue),

    /// Array subscript access.
    ArraySubscript(CQualTypeId, CExprId, CExprId, LRValue),

    /// Ternary conditional operator.
    Conditional(CQualTypeId, CExprId, CExprId, CExprId),

    /// Binary conditional operator `?:` (GNU extension).
    BinaryConditional(CQualTypeId, CExprId, CExprId),

    /// Initializer list.
    ///
    /// * type
    /// * initializers
    /// * union field
    /// * syntactic form
    InitList(CQualTypeId, Vec<CExprId>, Option<CFieldId>, Option<CExprId>),

    /// Designated initializer.
    ImplicitValueInit(CQualTypeId),

    /// Parenthesized expression.
    ///
    /// Ignored, but needed so we have a corresponding node.
    Paren(CQualTypeId, CExprId),

    /// Compound literal.
    CompoundLiteral(CQualTypeId, CExprId),

    /// Imaginary literal.
    ImaginaryLiteral(CQualTypeId, CExprId),

    /// Predefined expression.
    Predefined(CQualTypeId, CExprId),

    /// Statement expression.
    Statements(CQualTypeId, CStmtId),

    /// Variable argument list.
    VAArg(CQualTypeId, CExprId),

    /// Unsupported shuffle vector operation.
    ShuffleVector(CQualTypeId, Vec<CExprId>),

    /// Unsupported convert vector operation.
    ConvertVector(CQualTypeId, Vec<CExprId>),

    /// From syntactic form of initializer list expressions.
    DesignatedInitExpr(CQualTypeId, Vec<Designator>, CExprId),

    /// GNU choose expression.
    ///
    /// * condition
    /// * true expr
    /// * false expr
    /// * was condition true?
    Choose(CQualTypeId, CExprId, CExprId, CExprId, bool),

    /// GNU/C11 atomic expression.
    Atomic {
        typ: CQualTypeId,
        name: String,
        ptr: CExprId,
        order: CExprId,
        val1: Option<CExprId>,
        order_fail: Option<CExprId>,
        val2: Option<CExprId>,
        weak: Option<CExprId>,
    },

    BadExpr,
}

#[derive(Copy, Debug, Clone)]
pub enum MemberKind {
    Arrow,
    Dot,
}

impl CExprKind {
    pub fn lrvalue(&self) -> LRValue {
        match *self {
            CExprKind::Unary(_, _, _, lrvalue)
            | CExprKind::DeclRef(_, _, lrvalue)
            | CExprKind::ImplicitCast(_, _, _, _, lrvalue)
            | CExprKind::ExplicitCast(_, _, _, _, lrvalue)
            | CExprKind::Member(_, _, _, _, lrvalue)
            | CExprKind::ArraySubscript(_, _, _, lrvalue) => lrvalue,
            _ => LRValue::RValue,
        }
    }

    pub fn get_qual_type(&self) -> Option<CQualTypeId> {
        self.clone().get_qual_type_mut().copied()
    }

    pub fn get_qual_type_mut(&mut self) -> Option<&mut CQualTypeId> {
        match self {
            CExprKind::BadExpr => None,
            CExprKind::Literal(ty, _)
            | CExprKind::OffsetOf(ty, _)
            | CExprKind::Unary(ty, _, _, _)
            | CExprKind::UnaryType(ty, _, _, _)
            | CExprKind::Binary(ty, _, _, _, _, _)
            | CExprKind::ImplicitCast(ty, _, _, _, _)
            | CExprKind::ExplicitCast(ty, _, _, _, _)
            | CExprKind::DeclRef(ty, _, _)
            | CExprKind::Call(ty, _, _)
            | CExprKind::Member(ty, _, _, _, _)
            | CExprKind::ArraySubscript(ty, _, _, _)
            | CExprKind::Conditional(ty, _, _, _)
            | CExprKind::BinaryConditional(ty, _, _)
            | CExprKind::InitList(ty, _, _, _)
            | CExprKind::ImplicitValueInit(ty)
            | CExprKind::Paren(ty, _)
            | CExprKind::CompoundLiteral(ty, _)
            | CExprKind::ImaginaryLiteral(ty, _)
            | CExprKind::Predefined(ty, _)
            | CExprKind::Statements(ty, _)
            | CExprKind::VAArg(ty, _)
            | CExprKind::ShuffleVector(ty, _)
            | CExprKind::ConvertVector(ty, _)
            | CExprKind::DesignatedInitExpr(ty, _, _)
            | CExprKind::ConstantExpr(ty, _, _) => Some(ty),
            CExprKind::Choose(ty, _, _, _, _) | CExprKind::Atomic { typ: ty, .. } => Some(ty),
        }
    }

    pub fn get_type(&self) -> Option<CTypeId> {
        self.get_qual_type().map(|x| x.ctype)
    }

    /// Try to determine the truthiness or falsiness of the expression. Return `None` if we can't
    /// say anything.
    pub fn get_bool(&self) -> Option<bool> {
        match *self {
            CExprKind::Literal(_, ref lit) => Some(lit.get_bool()),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CastKind {
    BitCast,
    LValueToRValue,
    NoOp,
    ToUnion,
    ArrayToPointerDecay,
    FunctionToPointerDecay,
    NullToPointer,
    IntegralToPointer,
    PointerToIntegral,
    ToVoid,
    IntegralCast,
    IntegralToBoolean,
    IntegralToFloating,
    FloatingToIntegral,
    FloatingToBoolean,
    BooleanToSignedIntegral,
    PointerToBoolean,
    FloatingCast,
    FloatingRealToComplex,
    FloatingComplexToReal,
    FloatingComplexCast,
    FloatingComplexToIntegralComplex,
    IntegralRealToComplex,
    IntegralComplexToReal,
    IntegralComplexToBoolean,
    IntegralComplexCast,
    IntegralComplexToFloatingComplex,
    BuiltinFnToFnPtr,
    VectorSplat,
    AtomicToNonAtomic,
    NonAtomicToAtomic,
}

impl CastKind {
    pub fn from_types(source_ty_kind: &CTypeKind, target_ty_kind: &CTypeKind) -> Option<Self> {
        if source_ty_kind == target_ty_kind {
            return Some(CastKind::NoOp);
        }

        Some(match (source_ty_kind, target_ty_kind) {
            (CTypeKind::Atomic(..), _) if !matches!(target_ty_kind, CTypeKind::Atomic(..)) => {
                CastKind::AtomicToNonAtomic
            }

            (_, CTypeKind::Atomic(..)) if !matches!(source_ty_kind, CTypeKind::Atomic(..)) => {
                CastKind::NonAtomicToAtomic
            }

            (CTypeKind::VariableArray(..), CTypeKind::Pointer(..))
            | (CTypeKind::ConstantArray(..), CTypeKind::Pointer(..))
            | (CTypeKind::IncompleteArray(..), CTypeKind::Pointer(..)) => {
                CastKind::ArrayToPointerDecay
            }

            (CTypeKind::Function(..), CTypeKind::Pointer(..)) => CastKind::FunctionToPointerDecay,

            (CTypeKind::Bool, CTypeKind::Pointer(..)) => CastKind::IntegralToPointer,

            (_, CTypeKind::Pointer(..)) if source_ty_kind.is_enum_or_integral_type() => {
                CastKind::IntegralToPointer
            }

            (CTypeKind::Pointer(..), CTypeKind::Bool) => CastKind::PointerToBoolean,

            (CTypeKind::Pointer(..), _) if target_ty_kind.is_enum_or_integral_type() => {
                CastKind::PointerToIntegral
            }

            (_, CTypeKind::Bool) if source_ty_kind.is_enum_or_integral_type() => {
                CastKind::IntegralToBoolean
            }

            (CTypeKind::Bool, _) if target_ty_kind.is_signed_integral_type() => {
                CastKind::BooleanToSignedIntegral
            }

            (CTypeKind::Bool, _) if target_ty_kind.is_enum_or_integral_type() => {
                CastKind::IntegralCast
            }

            (_, _)
                if source_ty_kind.is_enum_or_integral_type()
                    && target_ty_kind.is_enum_or_integral_type() =>
            {
                CastKind::IntegralCast
            }

            (CTypeKind::Bool, _) if target_ty_kind.is_floating_type() => {
                CastKind::IntegralToFloating
            }

            (_, _)
                if source_ty_kind.is_enum_or_integral_type()
                    && target_ty_kind.is_floating_type() =>
            {
                CastKind::IntegralToFloating
            }

            (_, CTypeKind::Bool) if source_ty_kind.is_floating_type() => {
                CastKind::FloatingToBoolean
            }

            (_, _)
                if source_ty_kind.is_floating_type()
                    && target_ty_kind.is_enum_or_integral_type() =>
            {
                CastKind::FloatingToIntegral
            }

            (_, _) if source_ty_kind.is_floating_type() && target_ty_kind.is_floating_type() => {
                CastKind::FloatingCast
            }

            (CTypeKind::Pointer(..), CTypeKind::Pointer(..)) => CastKind::BitCast,

            // Ignoring Complex casts for now
            _ => return None,
        })
    }
}

/// Represents a unary operator in C (6.5.3 Unary operators) and GNU C extensions
#[derive(Debug, Clone, Copy)]
pub enum CUnOp {
    AddressOf,     // &x
    Deref,         // *x
    Plus,          // +x
    PostIncrement, // x++
    PreIncrement,  // ++x
    Negate,        // -x
    PostDecrement, // x--
    PreDecrement,  // --x
    Complement,    // ~x
    Not,           // !x
    Real,          // [GNU C] __real x
    Imag,          // [GNU C] __imag x
    Extension,     // [GNU C] __extension__ x
    Coawait,       // [C++ Coroutines] co_await x
}

impl CUnOp {
    pub fn as_str(&self) -> &'static str {
        use CUnOp::*;
        match self {
            AddressOf => "&",
            Deref => "*",
            Plus => "+",
            PreIncrement => "++",
            PostIncrement => "++",
            Negate => "-",
            PreDecrement => "--",
            PostDecrement => "--",
            Complement => "~",
            Not => "!",
            Real => "__real",
            Imag => "__imag",
            Extension => "__extension__",
            Coawait => "co_await",
        }
    }

    /// Obtain the expected type of a unary expression based on the operator and its argument type
    pub fn expected_result_type(
        &self,
        ast_context: &TypedAstContext,
        arg_type: CQualTypeId,
    ) -> Option<CQualTypeId> {
        use CUnOp::*;
        let resolved_ty = ast_context.resolve_type(arg_type.ctype);
        Some(match self {
            // We could construct CTypeKind::Pointer here, but it is not guaranteed to have a
            // corresponding `CTypeId` in the `TypedAstContext`, so bail out instead
            AddressOf => return None,
            Deref => {
                if let CTypeKind::Pointer(inner) = resolved_ty.kind {
                    inner
                } else {
                    panic!("dereferencing non-pointer type!")
                }
            }
            Not => {
                return ast_context
                    .try_type_for_kind(&CTypeKind::Int)
                    .map(CQualTypeId::new)
            }
            Real | Imag => {
                if let CTypeKind::Complex(inner) = resolved_ty.kind {
                    CQualTypeId::new(inner)
                } else {
                    panic!("__real or __imag applied to non-complex type!")
                }
            }
            Coawait => panic!("trying to propagate co_await type"),
            _ => CQualTypeId::new(arg_type.ctype),
        })
    }
}

impl Display for CUnOp {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.as_str())
    }
}

/// Represents a unary type operator in C
#[derive(Debug, Clone, Copy)]
pub enum CUnTypeOp {
    SizeOf,
    AlignOf,
    PreferredAlignOf,
}

impl CUnTypeOp {
    pub fn as_str(&self) -> &'static str {
        use CUnTypeOp::*;
        match self {
            SizeOf => "sizeof",
            AlignOf => "alignof",
            PreferredAlignOf => "__alignof",
        }
    }
}

impl Display for CUnTypeOp {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.as_str())
    }
}

impl CUnOp {
    pub fn underlying_compound_assignment(&self) -> Option<CBinOp> {
        Some(match self {
            CUnOp::PreIncrement | CUnOp::PostIncrement => CBinOp::AssignAdd,
            CUnOp::PreDecrement | CUnOp::PostDecrement => CBinOp::AssignSubtract,
            _ => return None,
        })
    }

    /// Returns whether the operator is placed before its operand.
    pub fn is_prefix(&self) -> bool {
        !matches!(*self, CUnOp::PostIncrement | CUnOp::PostDecrement)
    }
}

/// Represents a binary operator in C (6.5.5 Multiplicative operators - 6.5.14 Logical OR operator)
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CBinOp {
    Multiply,     // *
    Divide,       // /
    Modulus,      // %
    Add,          // +
    Subtract,     // -
    ShiftLeft,    // <<
    ShiftRight,   // >>
    Less,         // <
    Greater,      // >
    LessEqual,    // <=
    GreaterEqual, // >=
    EqualEqual,   // ==
    NotEqual,     // !=
    BitAnd,       // &
    BitXor,       // ^
    BitOr,        // |
    And,          // &&
    Or,           // ||

    AssignAdd,        // +=
    AssignSubtract,   // -=
    AssignMultiply,   // *=
    AssignDivide,     // /=
    AssignModulus,    // %=
    AssignBitXor,     // ^=
    AssignShiftLeft,  // <<=
    AssignShiftRight, // >>=
    AssignBitOr,      // |=
    AssignBitAnd,     // &=

    Assign, // =
    Comma,  // ,
}

impl CBinOp {
    pub fn as_str(&self) -> &'static str {
        use CBinOp::*;
        match self {
            Multiply => "*",
            Divide => "/",
            Modulus => "%",
            Add => "+",
            Subtract => "-",
            ShiftLeft => "<<",
            ShiftRight => ">>",
            Less => "<",
            Greater => ">",
            LessEqual => "<=",
            GreaterEqual => ">=",
            EqualEqual => "==",
            NotEqual => "!=",
            BitAnd => "&",
            BitXor => "^",
            BitOr => "|",
            And => "&&",
            Or => "||",

            AssignAdd => "+=",
            AssignSubtract => "-=",
            AssignMultiply => "*=",
            AssignDivide => "/=",
            AssignModulus => "%=",
            AssignBitXor => "^=",
            AssignShiftLeft => "<<=",
            AssignShiftRight => ">>=",
            AssignBitOr => "|=",
            AssignBitAnd => "&=",

            Assign => "=",
            Comma => ", ",
        }
    }

    pub fn wrapping_method(&self) -> &'static str {
        match self {
            CBinOp::Add => "wrapping_add",
            CBinOp::Subtract => "wrapping_sub",
            CBinOp::Multiply => "wrapping_mul",
            CBinOp::Divide => "wrapping_div",
            CBinOp::Modulus => "wrapping_rem",
            _ => panic!(
                "CBinOp {:?} is not a valid Rust wrapping arithmetic method",
                self
            ),
        }
    }

    /// Is this a (non-assignment) arithmetic operator?
    pub fn is_arithmetic(&self) -> bool {
        use CBinOp::*;
        matches!(self, Add | Subtract | Multiply | Divide | Modulus)
    }

    /// Is this a (non-assignment) arithmetic operator that can be used with pointers?
    pub fn is_pointer_arithmetic(&self) -> bool {
        use CBinOp::*;
        matches!(self, Add | Subtract)
    }

    /// Is this a (non-assignment, non-shift) bitwise operator?
    pub fn is_bitwise(&self) -> bool {
        use CBinOp::*;
        matches!(self, BitAnd | BitOr | BitXor)
    }

    /// Is this a (non-assignment) bitshift operator?
    pub fn is_bitshift(&self) -> bool {
        use CBinOp::*;
        matches!(self, ShiftLeft | ShiftRight)
    }

    /// Is this a logical operator?
    pub fn is_logical(&self) -> bool {
        use CBinOp::*;
        matches!(self, And | Or)
    }

    /// Is this a comparison operator?
    pub fn is_comparison(&self) -> bool {
        use CBinOp::*;
        matches!(
            self,
            EqualEqual | NotEqual | Less | Greater | LessEqual | GreaterEqual
        )
    }

    /// Is this a (simple or compound) assignment operator?
    pub fn is_assignment(&self) -> bool {
        matches!(self, Self::Assign) || self.underlying_assignment().is_some()
    }

    /// Maps compound assignment operators to operator underlying them, and returns `None` for all
    /// other operators.
    ///
    /// For example, `AssignAdd` maps to `Some(Add)` but `Add` maps to `None`.
    pub fn underlying_assignment(&self) -> Option<CBinOp> {
        use CBinOp::*;
        Some(match *self {
            AssignAdd => Add,
            AssignSubtract => Subtract,
            AssignMultiply => Multiply,
            AssignDivide => Divide,
            AssignModulus => Modulus,
            AssignBitXor => BitXor,
            AssignShiftLeft => ShiftLeft,
            AssignShiftRight => ShiftRight,
            AssignBitOr => BitOr,
            AssignBitAnd => BitAnd,
            _ => return None,
        })
    }

    /// Does the rust equivalent of this operator have type (T, T) -> U?
    pub fn input_types_same(&self) -> bool {
        self.is_arithmetic()
            || self.is_bitwise()
            || self.is_logical()
            || self.is_comparison()
            || self.is_assignment()
    }
}

impl From<CBinOp> for BinOp {
    fn from(op: CBinOp) -> Self {
        match op {
            CBinOp::Multiply => BinOp::Mul(Default::default()),
            CBinOp::Divide => BinOp::Div(Default::default()),
            CBinOp::Modulus => BinOp::Rem(Default::default()),
            CBinOp::Add => BinOp::Add(Default::default()),
            CBinOp::Subtract => BinOp::Sub(Default::default()),
            CBinOp::ShiftLeft => BinOp::Shl(Default::default()),
            CBinOp::ShiftRight => BinOp::Shr(Default::default()),
            CBinOp::Less => BinOp::Lt(Default::default()),
            CBinOp::Greater => BinOp::Gt(Default::default()),
            CBinOp::LessEqual => BinOp::Le(Default::default()),
            CBinOp::GreaterEqual => BinOp::Ge(Default::default()),
            CBinOp::EqualEqual => BinOp::Eq(Default::default()),
            CBinOp::NotEqual => BinOp::Ne(Default::default()),
            CBinOp::BitAnd => BinOp::BitAnd(Default::default()),
            CBinOp::BitXor => BinOp::BitXor(Default::default()),
            CBinOp::BitOr => BinOp::BitOr(Default::default()),
            CBinOp::And => BinOp::And(Default::default()),
            CBinOp::Or => BinOp::Or(Default::default()),

            CBinOp::AssignAdd => BinOp::AddAssign(Default::default()),
            CBinOp::AssignSubtract => BinOp::SubAssign(Default::default()),
            CBinOp::AssignMultiply => BinOp::MulAssign(Default::default()),
            CBinOp::AssignDivide => BinOp::DivAssign(Default::default()),
            CBinOp::AssignModulus => BinOp::RemAssign(Default::default()),
            CBinOp::AssignBitXor => BinOp::BitXorAssign(Default::default()),
            CBinOp::AssignShiftLeft => BinOp::ShlAssign(Default::default()),
            CBinOp::AssignShiftRight => BinOp::ShrAssign(Default::default()),
            CBinOp::AssignBitOr => BinOp::BitOrAssign(Default::default()),
            CBinOp::AssignBitAnd => BinOp::BitAndAssign(Default::default()),

            _ => panic!("CBinOp {:?} is not a valid Rust BinOp", op),
        }
    }
}

impl Display for CBinOp {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.as_str())
    }
}

#[derive(Eq, PartialEq, Debug, Copy, Clone)]
pub enum IntBase {
    Dec,
    Hex,
    Oct,
}

#[derive(Debug, Clone)]
pub enum CLiteral {
    Integer(u64, IntBase), // value and base
    Character(u64),
    Floating(f64, String),
    String(Vec<u8>, u8), // Literal bytes and unit byte width
}

impl CLiteral {
    /// Determine the truthiness or falsiness of the literal.
    pub fn get_bool(&self) -> bool {
        use CLiteral::*;
        match *self {
            Integer(x, _) => x != 0u64,
            Character(x) => x != 0u64,
            Floating(x, _) => x != 0f64,
            _ => true,
        }
    }
}

/// Represents a constant integer expression as used in a case expression
#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub enum ConstIntExpr {
    U(u64),
    I(i64),
}

/// Represents a statement in C (6.8 Statements)
///
/// Reflects the types in <http://clang.llvm.org/doxygen/classclang_1_1Stmt.html>
#[derive(Debug, Clone)]
pub enum CStmtKind {
    // Labeled statements (6.8.1)
    //
    // All of these have a `CStmtId` to represent the substatement that comes after them
    Label(CStmtId),
    Case(CExprId, CStmtId, ConstIntExpr),
    Default(CStmtId),

    // Compound statements (6.8.2)
    Compound(Vec<CStmtId>),

    // Expression and null statements (6.8.3)
    Expr(CExprId),
    Empty,

    // Selection statements (6.8.4)
    If {
        scrutinee: CExprId,
        true_variant: CStmtId,
        false_variant: Option<CStmtId>,
    },
    Switch {
        scrutinee: CExprId,
        body: CStmtId,
    },

    // Iteration statements (6.8.5)
    While {
        condition: CExprId,
        body: CStmtId,
    },
    DoWhile {
        body: CStmtId,
        condition: CExprId,
    },
    ForLoop {
        init: Option<CStmtId>,
        condition: Option<CExprId>,
        increment: Option<CExprId>,
        body: CStmtId,
    },

    // Jump statements (6.8.6)
    Goto(CLabelId),
    Break,
    Continue,
    Return(Option<CExprId>),

    // Declarations (variables, etc.)
    Decls(Vec<CDeclId>),

    // GCC inline assembly
    Asm {
        asm: String,
        inputs: Vec<AsmOperand>,
        outputs: Vec<AsmOperand>,
        clobbers: Vec<String>,
        is_volatile: bool,
    },

    // Statements annotated with attributes. The substatement can be a NULL
    // statement in case of __attribute__((__fallthrough__)) at the end of a
    // case statement
    Attributed {
        attributes: IndexSet<Attribute>,
        substatement: CStmtId,
    },

    BadStmt,
}

#[derive(Clone, Debug)]
pub struct AsmOperand {
    pub constraints: String,
    pub expression: CExprId,
}

/// Type qualifiers (6.7.3)
#[derive(Debug, Copy, Clone, Default, PartialEq, Eq, Hash)]
pub struct Qualifiers {
    /// The `const` qualifier, which marks lvalues as non-assignable.
    ///
    /// We make use of `const` in only two places:
    ///   * Variable and function bindings (which matches up to Rust's `mut` or not bindings)
    ///   * The pointed type in pointers (which matches up to Rust's `*const`/`*mut`)
    pub is_const: bool,

    pub is_restrict: bool,

    /// The `volatile` qualifier, which prevents the compiler from reordering accesses through such
    /// qualified lvalues past other observable side effects (other accesses, or sequence points).
    ///
    /// The part here about not reordering (or changing in any way) access to something volatile
    /// can be replicated in Rust via `std::ptr::read_volatile`  and `std::ptr::write_volatile`.
    /// Since Rust's execution model is still unclear, I am unsure that we get all of the guarantees
    /// `volatile` needs, especially regarding reordering of other side-effects.
    ///
    /// To see where we use `volatile`, check the call-sites of `Translation::volatile_write` and
    /// `Translation::volatile_read`.
    pub is_volatile: bool,
}

impl Qualifiers {
    /// Aggregate qualifier information from two sources.
    pub fn and(self, other: Qualifiers) -> Qualifiers {
        Qualifiers {
            is_const: self.is_const || other.is_const,
            is_restrict: self.is_restrict || other.is_restrict,
            is_volatile: self.is_volatile || other.is_volatile,
        }
    }

    pub fn mutability(self) -> Mutability {
        match self.is_const {
            true => Mutability::Immutable,
            false => Mutability::Mutable,
        }
    }

    pub(crate) fn not_volatile(self) -> Self {
        Self {
            is_volatile: false,
            ..self
        }
    }
}

/// Qualified type
#[derive(Debug, Copy, Clone, PartialEq, Eq, Hash)]
pub struct CQualTypeId {
    pub qualifiers: Qualifiers,
    pub ctype: CTypeId,
}

impl CQualTypeId {
    pub fn new(ctype: CTypeId) -> Self {
        Self {
            qualifiers: Qualifiers::default(),
            ctype,
        }
    }

    pub fn with_ctype(self, ctype: CTypeId) -> Self {
        Self { ctype, ..self }
    }

    pub fn mutability(self) -> Mutability {
        self.qualifiers.mutability()
    }

    pub(crate) fn not_volatile(self) -> Self {
        Self {
            qualifiers: self.qualifiers.not_volatile(),
            ..self
        }
    }
}

impl From<CTypeId> for CQualTypeId {
    fn from(value: CTypeId) -> Self {
        CQualTypeId::new(value)
    }
}

// TODO: these may be interesting, but I'm not sure if they fit here:
//
//  * UnaryTransformType <http://clang.llvm.org/doxygen/classclang_1_1UnaryTransformType.html>
//  * AdjustedType <http://clang.llvm.org/doxygen/classclang_1_1AdjustedType.html>

/// Represents a type in C (6.2.5 Types)
///
/// Reflects the types in <http://clang.llvm.org/doxygen/classclang_1_1Type.html>
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum CTypeKind {
    Void,

    // Boolean type (6.2.5.2)
    Bool,

    // Character type (6.2.5.3)
    Char,

    // Signed types (6.2.5.4)
    SChar,
    Short,
    Int,
    Long,
    LongLong,

    // Unsigned types (6.2.5.6) (actually this also includes `_Bool`)
    UChar,
    UShort,
    UInt,
    ULong,
    ULongLong,

    // Real floating types (6.2.5.10). Ex: `double`
    Float,
    Double,
    LongDouble,

    // Clang specific types
    Int128,
    UInt128,

    Complex(CTypeId),

    // Pointer types (6.7.5.1)
    Pointer(CQualTypeId),

    // C++ Reference
    Reference(CQualTypeId),

    // Array types (6.7.5.2)
    //
    // A qualifier on an array type means the same thing as a qualifier on its element type. Since
    // Clang tracks the qualifiers in both places, we choose to discard qualifiers on the element
    // type.
    //
    // The size expression on a variable-length array is optional, it might be replaced with `*`
    ConstantArray(CTypeId, usize),
    IncompleteArray(CTypeId),
    VariableArray(CTypeId, Option<CExprId>),

    // Type of type or expression (GCC extension)
    TypeOf(CTypeId),
    TypeOfExpr(CExprId),

    // Function type (6.7.5.3)
    //
    // Note a function taking no arguments should have one `void` argument. Functions without any
    // arguments are in K&R format.
    // Flags: is_variable_argument, is_noreturn, has prototype
    Function(CQualTypeId, Vec<CQualTypeId>, bool, bool, bool),

    // Type definition type (6.7.7)
    Typedef(CTypedefId),

    // Represents a pointer type decayed from an array or function type.
    Decayed(CTypeId),
    Elaborated(CTypeId),

    // Type wrapped in parentheses
    Paren(CTypeId),

    // Struct type
    Struct(CRecordId),

    // Union type
    Union(CRecordId),

    // Enum definition type
    Enum(CEnumId),

    BuiltinFn,

    Attributed(CQualTypeId, Option<Attribute>),

    BlockPointer(CQualTypeId),

    Vector(CQualTypeId, usize),

    Half,
    BFloat16,

    // ARM Scalable Vector Extension types
    // TODO: represent all the individual types in AArch64SVEACLETypes.def
    UnhandledSveType,

    Float128,
    // Atomic types (6.7.2.4)
    Atomic(CQualTypeId),

    // Rust sized types, pullback'd into C so that we can treat uint16_t, etc. as real types.
    Int8,
    Int16,
    Int32,
    Int64,
    IntPtr,
    UInt8,
    UInt16,
    UInt32,
    UInt64,
    UIntPtr,
    IntMax,
    UIntMax,
    Size,
    SSize,
    PtrDiff,
    WChar,

    // `__auto_type` with its deduced actual type.
    Auto(CTypeId),
}

impl CTypeKind {
    /// Kinds for C primitive types. These are emitted by the compiler, but possibly only if
    /// they are actually used in the code.
    pub const PRIMITIVE_KINDS: [CTypeKind; 16] = {
        use CTypeKind::*;
        [
            Void, Bool, Char, SChar, Short, Int, Long, LongLong, UChar, UShort, UInt, ULong,
            ULongLong, Float, Double, LongDouble,
        ]
    };

    /// Kinds for Rust types that are pulled back into C, for more fine-grained translation.
    pub const PULLBACK_KINDS: [CTypeKind; 16] = {
        use CTypeKind::*;
        [
            Int8, Int16, Int32, Int64, IntPtr, UInt8, UInt16, UInt32, UInt64, UIntPtr, IntMax,
            UIntMax, Size, SSize, PtrDiff, WChar,
        ]
    };

    pub fn as_str(&self) -> &'static str {
        use CTypeKind::*;
        match self {
            Void => "void",
            Bool => "_Bool",

            _ => {
                if let Some(integer_kind) = self.integer_kind() {
                    integer_kind.as_str()
                } else if let Some(floating_kind) = self.floating_kind() {
                    floating_kind.as_str()
                } else {
                    unimplemented!("Printer::print_type({:?})", self)
                }
            }
        }
    }

    pub fn is_bool(&self) -> bool {
        matches!(*self, Self::Bool)
    }

    pub(crate) fn integer_kind(&self) -> Option<CIntegerKind> {
        Some(match self {
            CTypeKind::Char => CIntegerKind::Char,
            CTypeKind::SChar => CIntegerKind::SChar,
            CTypeKind::Short => CIntegerKind::Short,
            CTypeKind::Int => CIntegerKind::Int,
            CTypeKind::Long => CIntegerKind::Long,
            CTypeKind::LongLong => CIntegerKind::LongLong,

            CTypeKind::UChar => CIntegerKind::UChar,
            CTypeKind::UShort => CIntegerKind::UShort,
            CTypeKind::UInt => CIntegerKind::UInt,
            CTypeKind::ULong => CIntegerKind::ULong,
            CTypeKind::ULongLong => CIntegerKind::ULongLong,

            CTypeKind::Int8 => CIntegerKind::Int8,
            CTypeKind::Int16 => CIntegerKind::Int16,
            CTypeKind::Int32 => CIntegerKind::Int32,
            CTypeKind::Int64 => CIntegerKind::Int64,
            CTypeKind::Int128 => CIntegerKind::Int128,

            CTypeKind::UInt8 => CIntegerKind::UInt8,
            CTypeKind::UInt16 => CIntegerKind::UInt16,
            CTypeKind::UInt32 => CIntegerKind::UInt32,
            CTypeKind::UInt64 => CIntegerKind::UInt64,
            CTypeKind::UInt128 => CIntegerKind::UInt128,

            CTypeKind::IntMax => CIntegerKind::IntMax,
            CTypeKind::UIntMax => CIntegerKind::UIntMax,

            CTypeKind::IntPtr => CIntegerKind::IntPtr,
            CTypeKind::UIntPtr => CIntegerKind::UIntPtr,
            CTypeKind::Size => CIntegerKind::Size,
            CTypeKind::SSize => CIntegerKind::SSize,
            CTypeKind::PtrDiff => CIntegerKind::PtrDiff,

            CTypeKind::WChar => CIntegerKind::WChar,

            _ => return None,
        })
    }

    pub fn is_integral_type(&self) -> bool {
        self.integer_kind().is_some()
    }

    pub fn is_unsigned_integral_type(&self) -> bool {
        self.integer_kind()
            .is_some_and(|integer_kind| !integer_kind.is_signed())
    }

    pub fn is_signed_integral_type(&self) -> bool {
        self.integer_kind()
            .is_some_and(|integer_kind| integer_kind.is_signed())
    }

    pub(crate) fn floating_kind(&self) -> Option<CFloatingKind> {
        Some(match self {
            CTypeKind::Float => CFloatingKind::Float,
            CTypeKind::Double => CFloatingKind::Double,
            CTypeKind::LongDouble => CFloatingKind::LongDouble,

            CTypeKind::Half => CFloatingKind::Half,
            CTypeKind::BFloat16 => CFloatingKind::BFloat16,
            CTypeKind::Float128 => CFloatingKind::Float128,

            _ => return None,
        })
    }

    pub fn is_floating_type(&self) -> bool {
        self.floating_kind().is_some()
    }

    pub fn is_enum(&self) -> bool {
        matches!(*self, Self::Enum { .. })
    }

    pub fn is_enum_or_integral_type(&self) -> bool {
        self.is_integral_type() || self.is_enum()
    }

    pub fn is_pointer(&self) -> bool {
        matches!(*self, Self::Pointer { .. })
    }

    pub fn is_scalar(&self) -> bool {
        self.is_bool()
            || self.is_integral_type()
            || self.is_floating_type()
            || self.is_enum()
            || self.is_pointer()
    }

    pub fn is_vector(&self) -> bool {
        matches!(self, Self::Vector { .. })
    }

    /// Return the element type of a pointer or array
    pub fn element_ty(&self) -> Option<CTypeId> {
        Some(match *self {
            Self::Pointer(ty) => ty.ctype,
            Self::ConstantArray(ty, _) => ty,
            Self::IncompleteArray(ty) => ty,
            Self::VariableArray(ty, _) => ty,
            _ => return None,
        })
    }

    pub fn as_underlying_decl(&self) -> Option<CDeclId> {
        use CTypeKind::*;
        match *self {
            Struct(decl_id) | Union(decl_id) | Enum(decl_id) => Some(decl_id),
            _ => None,
        }
    }

    pub fn as_decl_or_typedef(&self) -> Option<CDeclId> {
        use CTypeKind::*;
        match *self {
            Typedef(decl_id) | Struct(decl_id) | Union(decl_id) | Enum(decl_id) => Some(decl_id),
            _ => None,
        }
    }

    /// Choose the smaller, simpler of the two types if they are cast-compatible.
    pub fn smaller_compatible_type(ty1: CTypeKind, ty2: CTypeKind) -> Option<CTypeKind> {
        let int = |ty: &Self| ty.is_integral_type() || ty.is_bool();
        let float = Self::is_floating_type;

        use CTypeKind::*;
        let ty = match (&ty1, &ty2) {
            (ty, ty2) if ty == ty2 => ty1,
            (Void, _) => ty2,
            (Bool, ty) | (ty, Bool) if int(ty) => Bool,

            (Char, ty) | (ty, Char) if int(ty) => Char,
            (SChar, ty) | (ty, SChar) if int(ty) => SChar,
            (UChar, ty) | (ty, UChar) if int(ty) => UChar,

            (Short, ty) | (ty, Short) if int(ty) => Short,
            (UShort, ty) | (ty, UShort) if int(ty) => UShort,

            (Int, ty) | (ty, Int) if int(ty) => Int,
            (UInt, ty) | (ty, UInt) if int(ty) => UInt,

            (Float, ty) | (ty, Float) if float(ty) || int(ty) => Float,

            (Long, ty) | (ty, Long) if int(ty) => Long,
            (ULong, ty) | (ty, ULong) if int(ty) => ULong,

            (Double, ty) | (ty, Double) if float(ty) || int(ty) => Double,

            (LongLong, ty) | (ty, LongLong) if int(ty) => LongLong,
            (ULongLong, ty) | (ty, ULongLong) if int(ty) => ULongLong,

            (LongDouble, ty) | (ty, LongDouble) if float(ty) || int(ty) => LongDouble,
            (Float128, ty) | (ty, Float128) if float(ty) || int(ty) => Float128,

            (Int128, ty) | (ty, Int128) if int(ty) => Int128,
            (UInt128, ty) | (ty, UInt128) if int(ty) => UInt128,

            // Integer to pointer conversion. We want to keep the integer and
            // cast to a pointer at use.
            (Pointer(_), ty) if int(ty) => ty2,
            (ty, Pointer(_)) if int(ty) => ty1,

            // Array to pointer decay. We want to use the array and push the
            // decay to the use of the value.
            (Pointer(ptr_ty), ConstantArray(arr_ty, _))
            | (Pointer(ptr_ty), IncompleteArray(arr_ty))
            | (Pointer(ptr_ty), VariableArray(arr_ty, _))
                if ptr_ty.ctype == *arr_ty =>
            {
                ty2
            }
            (ConstantArray(arr_ty, _), Pointer(ptr_ty))
            | (IncompleteArray(arr_ty), Pointer(ptr_ty))
            | (VariableArray(arr_ty, _), Pointer(ptr_ty))
                if ptr_ty.ctype == *arr_ty =>
            {
                ty1
            }

            _ => return None,
        };
        Some(ty)
    }

    fn complex_real_type(&self) -> Option<CTypeId> {
        if let Self::Complex(real_type_id) = *self {
            Some(real_type_id)
        } else {
            None
        }
    }
}

impl Display for CTypeKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.as_str())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CIntegerKind {
    // Character type (6.2.5.3)
    Char,

    // Signed types (6.2.5.4)
    SChar,
    Short,
    Int,
    Long,
    LongLong,

    // Unsigned types (6.2.5.6)
    UChar,
    UShort,
    UInt,
    ULong,
    ULongLong,

    // Exact-sized types. Except for 128-bit types, which are a Clang extension, these do not exist
    // in C. They are pullback'd into the C AST so that we can treat uint16_t, etc. as real types.
    Int8,
    Int16,
    Int32,
    Int64,
    Int128,

    UInt8,
    UInt16,
    UInt32,
    UInt64,
    UInt128,

    // Largest-sized integers, pullback'd.
    IntMax,
    UIntMax,

    // Pointer-sized integers, pullback'd.
    IntPtr,
    UIntPtr,
    Size,
    SSize,
    PtrDiff,

    // Wide character, pullback'd.
    WChar,
}

impl CIntegerKind {
    pub(crate) const fn as_str(self) -> &'static str {
        use CIntegerKind::*;
        match self {
            Char => "char",

            SChar => "signed char",
            Short => "signed short",
            Int => "int",
            Long => "long",
            LongLong => "long long",

            UChar => "unsigned char",
            UShort => "unsigned short",
            UInt => "unsigned int",
            ULong => "unsigned long",
            ULongLong => "unsigned long long",

            Int8 => "int8_t",
            Int16 => "int16_t",
            Int32 => "int32_t",
            Int64 => "int64_t",
            Int128 => "__int128",

            UInt8 => "uint8_t",
            UInt16 => "uint16_t",
            UInt32 => "uint32_t",
            UInt64 => "uint64_t",
            UInt128 => "unsigned __int128",

            IntMax => "intmax_t",
            UIntMax => "uintmax_t",

            IntPtr => "intptr_t",
            UIntPtr => "uintptr_t",
            Size => "size_t",
            SSize => "ssize_t",
            PtrDiff => "ptrdiff_t",

            WChar => "wchar_t",
        }
    }

    pub(crate) const fn is_signed(self) -> bool {
        use CIntegerKind::*;

        match self {
            Char => true, // signed on the platforms we handle
            SChar => true,
            Short => true,
            Int => true,
            Long => true,
            LongLong => true,
            Int8 => true,
            Int16 => true,
            Int32 => true,
            Int64 => true,
            Int128 => true,
            IntMax => true,
            IntPtr => true,
            SSize => true,
            PtrDiff => true,

            UChar => false,
            UShort => false,
            UInt => false,
            ULong => false,
            ULongLong => false,
            UInt8 => false,
            UInt16 => false,
            UInt32 => false,
            UInt64 => false,
            UInt128 => false,
            UIntMax => false,
            UIntPtr => false,
            Size => false,
            WChar => false,
        }
    }

    /// Whether `value` is guaranteed to be in this integer type's range.
    ///
    /// The narrowest possible range allowed by the C standard is used. That means that,
    /// for example, `int` is only guaranteed to be 16 bits, `long` only 32 bits, `intptr_t` only
    /// 16 bits. `char` is considered an unsigned 7 bit value, because it can be signed or unsigned
    /// and thus only has a guaranteed range of 0 to 127.
    pub(crate) fn is_guaranteed_in_range(self, value: u64, is_negated: bool) -> bool {
        // TODO: Rust 1.97: use `value.bit_width()`.
        fn bit_width(value: u64) -> u32 {
            u64::BITS - value.leading_zeros()
        }

        let in_range_i =
            |bits: u32| -> bool { bits > bit_width(value.saturating_sub(is_negated as _)) };
        let in_range_u = |bits: u32| -> bool { !is_negated && bits >= bit_width(value) };

        use CIntegerKind::*;
        match self {
            Char => in_range_u(7),

            SChar => in_range_i(8),
            Short => in_range_i(16),
            Int => in_range_i(16),
            Long => in_range_i(32),
            LongLong => in_range_i(64),

            UChar => in_range_u(8),
            UShort => in_range_u(16),
            UInt => in_range_u(16),
            ULong => in_range_u(32),
            ULongLong => in_range_u(64),

            Int8 => in_range_i(8),
            Int16 => in_range_i(16),
            Int32 => in_range_i(32),
            Int64 => in_range_i(64),
            Int128 => in_range_i(128),

            UInt8 => in_range_u(8),
            UInt16 => in_range_u(16),
            UInt32 => in_range_u(32),
            UInt64 => in_range_u(64),
            UInt128 => in_range_u(128),

            IntMax => in_range_i(64),
            UIntMax => in_range_u(64),

            IntPtr => in_range_i(16),
            UIntPtr => in_range_u(16),
            Size => in_range_u(16),
            SSize => in_range_i(16),

            // `ptrdiff_t` must have a range of at least -65535 to +65535, the same range in both
            // negative and positive. That's because it must be able to hold the subtraction of any
            // two pointers or `uintptr_t` values.
            PtrDiff => value <= 0xFFFF,

            // As for `char`
            WChar => in_range_u(7),
        }
    }
}

impl Display for CIntegerKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.as_str())
    }
}

/// Real floating types (6.2.5.10). Ex: `double`
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CFloatingKind {
    Float,
    Double,
    LongDouble,

    Half,
    BFloat16,
    Float128,
}

impl CFloatingKind {
    pub(crate) const fn as_str(self) -> &'static str {
        use CFloatingKind::*;
        match self {
            Float => "float",
            Double => "double",
            LongDouble => "long double",
            Half => "half",
            BFloat16 => "bfloat16",
            Float128 => "__float128",
        }
    }

    /// Whether `value` is guaranteed to be in this floating-point type's range.
    /// Thus, the narrowest possible range is used.
    ///
    /// For example, for [`Self::LongDouble`], [`f64`]'s range is used.
    pub(crate) fn is_guaranteed_in_range(self, value: f64) -> bool {
        fn in_range<T: TryFrom<f64>>(value: f64) -> bool {
            T::try_from(value).is_ok()
        }

        use CFloatingKind::*;
        match self {
            // `f32: TryFrom<f64>` is not implemented.
            // C `float`s are not guaranteed to be `f32`,
            // but Rust (namely `libc`) doesn't support any platform where this isn't the case.
            Float => value >= f32::MIN as f64 && value <= f32::MAX as f64,

            // Similarly to `float`, `double` is not guaranteed to be `f64`,
            // but `libc` doesn't support any platform where this isn't the case.
            Double => in_range::<f64>(value),

            // `long double` (not `f128`) is only guaranteed to be at least as precise as a `double`.
            LongDouble => in_range::<f64>(value),

            // All `f64`s are valid `f128`s.
            Float128 => in_range::<f64>(value),

            // TODO Would like to depend on `half`.
            Half => todo!("f16 range"),
            BFloat16 => todo!("bf16 range"),
        }
    }
}

impl Display for CFloatingKind {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        write!(f, "{}", self.as_str())
    }
}

#[derive(Copy, Clone, Debug)]
pub enum Designator {
    Index(u64),
    Range(u64, u64),
    Field(CFieldId),
}

/// Enumeration of supported attributes for Declarations
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
pub enum Attribute {
    /// __attribute__((alias("foo"), __alias__("foo")))
    Alias(String),
    /// __attribute__((always_inline, __always_inline__))
    AlwaysInline,
    /// __attribute__((cleanup(func), __cleanup__(func)))
    Cleanup(CDeclId),
    /// __attribute__((cold, __cold__))
    Cold,
    /// Clang `__counted_by` / `__sized_by` (`_or_null`) bounds attribute on a
    /// pointer type. The `CExprId` is the count expression (typically a
    /// `DeclRefExpr` to a sibling field); absent if Clang did not provide one.
    CountedBy(CountAttributedKind, Option<CExprId>),
    /// __attribute__((gnu_inline, __gnu_inline__))
    GnuInline,
    /// __attribute__((no_inline, __no_inline__))
    NoInline,
    NoReturn,
    NotNull,
    Nullable,
    Packed,
    /// __attribute__((section("foo"), __section__("foo")))
    Section(String),
    /// __attribute__((used, __used__))
    Used,
    /// __attribute((visibility("hidden")))
    Visibility(String),
    /// __attribute__((fallthrough, __fallthrough__))
    Fallthrough,
}

#[derive(Copy, Clone, Debug, Eq, Hash, PartialEq)]
pub enum CountAttributedKind {
    CountedBy,
    SizedBy,
    CountedByOrNull,
    SizedByOrNull,
}

#[cfg(test)]
mod tests {
    use std::cmp::Ordering;

    use super::*;

    #[track_caller]
    fn check_transitivity<T, F, G>(elements: &[T], mut compare: F, fmt: G)
    where
        F: FnMut(&T, &T) -> Ordering,
        G: Fn(&T) -> String,
    {
        fn ord_to_str(ord: Ordering) -> &'static str {
            match ord {
                Ordering::Less => "<",
                Ordering::Equal => "==",
                Ordering::Greater => ">",
            }
        }

        let n = elements.len();
        for i in 0..n {
            let a = &elements[i];
            for j in 0..n {
                let b = &elements[j];
                for c in elements.iter().take(n) {
                    let ab = compare(a, b);
                    let bc = compare(b, c);
                    let ac = compare(a, c);
                    if ab == bc {
                        let [ab, bc, ac] = [ab, bc, ac].map(ord_to_str);
                        let [a, b, c] =
                            [a, b, c].map(|e| if ab == ac { String::new() } else { fmt(e) });
                        assert_eq!(ab, ac, "Total order (transitivity) has been violated: a {ab} b and b {bc} c, but a {ac} c
a = {a}
b = {b}
c = {c}
");
                    }
                }
            }
        }
    }

    #[test]
    fn test_compare_src_locs_ord() {
        let ctx = TypedAstContext {
            file_map: vec![0, 1, 2, 3, 4, 5, 4, 5],
            include_map: vec![
                vec![],
                vec![],
                vec![SrcLoc {
                    fileid: 2,
                    line: 6,
                    column: 10,
                }],
                vec![],
                vec![],
                vec![SrcLoc {
                    fileid: 5,
                    line: 6,
                    column: 10,
                }],
            ],
            files: vec![
                SrcFile {
                    path: Some(PathBuf::new()),
                    include_loc: None,
                };
                6
            ],
            ..Default::default()
        };
        let locs = &mut [
            SrcLoc {
                fileid: 5,
                line: 5,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 5,
                column: 1,
            },
            SrcLoc {
                fileid: 1,
                line: 5,
                column: 1,
            },
            SrcLoc {
                fileid: 1,
                line: 5,
                column: 1,
            },
            SrcLoc {
                fileid: 1,
                line: 10,
                column: 1,
            },
            SrcLoc {
                fileid: 1,
                line: 5,
                column: 1,
            },
            SrcLoc {
                fileid: 2,
                line: 4,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 3,
                column: 7,
            },
            SrcLoc {
                fileid: 5,
                line: 3,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 3,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 5,
                column: 7,
            },
            SrcLoc {
                fileid: 5,
                line: 5,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 5,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 5,
                column: 7,
            },
            SrcLoc {
                fileid: 5,
                line: 7,
                column: 7,
            },
            SrcLoc {
                fileid: 5,
                line: 7,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 7,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 9,
                column: 7,
            },
            SrcLoc {
                fileid: 5,
                line: 9,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 9,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 5,
                column: 7,
            },
            SrcLoc {
                fileid: 5,
                line: 5,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 5,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 8,
                column: 3,
            },
            SrcLoc {
                fileid: 5,
                line: 8,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 7,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 0,
                column: 4,
            },
            SrcLoc {
                fileid: 5,
                line: 0,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 2,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 98,
                column: 3,
            },
            SrcLoc {
                fileid: 5,
                line: 98,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 202,
                column: 1,
            },
            SrcLoc {
                fileid: 5,
                line: 202,
                column: 1,
            },
            SrcLoc {
                fileid: 7,
                line: 1,
                column: 1,
            },
            SrcLoc {
                fileid: 7,
                line: 3,
                column: 1,
            },
        ];

        check_transitivity(
            locs,
            |&a, &b| -> Ordering {
                let a = ctx.cmp_loc_include(a);
                let b = ctx.cmp_loc_include(b);
                a.cmp(&b)
            },
            |loc| format!("{loc}"),
        );

        // This should not panic.
        locs.sort_unstable_by_key(|&loc| ctx.cmp_loc_include(loc));
    }
}
