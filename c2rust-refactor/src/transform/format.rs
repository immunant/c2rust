use log::{info, warn};
use rustc_ast::ptr::P;
use rustc_ast::token::{Nonterminal, Token, TokenKind};
use rustc_ast::tokenstream::{Spacing, TokenTree};
use rustc_ast::*;
use rustc_data_structures::sync::Lrc;
use rustc_hir::def_id::DefId;
use rustc_span::{Span, DUMMY_SP};
use smallvec::smallvec;
use std::collections::{HashMap, HashSet};
use std::str;
use std::str::FromStr;

use crate::ast_builder::mk;
use crate::ast_manip::{visit_nodes, FlatMapNodes, MutVisitNodes};
use crate::command::{CommandState, Registry};
use crate::expect;
use crate::transform::Transform;
use crate::RefactorCtxt;

/// # `convert_format_args` Command
///
/// Usage: `convert_format_args`
///
/// Marks: `target`
///
/// For each function call, if one of its argument expressions is marked `target`,
/// then parse that argument as a `printf` format string, with the subsequent arguments as the
/// format args.  Replace both the format string and the args with an invocation of the Rust
/// `format_args!` macro.
///
/// This transformation applies casts to the remaining arguments to account for differences in
/// argument conversion behavior between C-style and Rust-style string formatting.  However, it
/// does not attempt to convert the `format_args!` output into something compatible with the
/// original C function.  This results in a type error, so this pass should usually be followed up
/// by an additional rewrite to change the function being called.
///
/// Example:
///
/// ```ignore
///     printf("hello %d\n", 123);
/// ```
///
/// If the string `"hello %d\n"` is marked `target`, then running
/// `convert_format_string` will replace this call with
///
/// ```ignore
///     printf(format_args!("hello {:}\n", 123 as i32));
/// ```
///
/// At this point, it would be wise to replace the `printf` expression with a function that accepts
/// the `std::fmt::Arguments` produced by `format_args!`.
pub struct ConvertFormatArgs;

impl Transform for ConvertFormatArgs {
    fn transform(&self, krate: &mut Crate, st: &CommandState, _cx: &RefactorCtxt) {
        MutVisitNodes::visit(krate, |e: &mut P<Expr>| {
            let fmt_idx = match e.kind {
                ExprKind::Call(_, ref args) => args.iter().position(|e| st.marked(e.id, "target")),
                _ => None,
            };
            if fmt_idx.is_none() {
                return;
            }
            let fmt_idx = fmt_idx.unwrap();

            let (func, args) = expect!([e.kind] ExprKind::Call(ref f, ref a) => (f, a));

            // Find the expr for the format string.  This may not be exactly args[fmt_idx] - the
            // user can mark the actual string literal in case there are casts/conversions applied.

            let mut old_fmt_str_expr = None;
            visit_nodes(&args[fmt_idx] as &Expr, |e: &Expr| {
                info!(
                    "  look at {:?} - marked? {} - {:?}",
                    e.id,
                    st.marked(e.id, "fmt_str"),
                    e
                );
                if st.marked(e.id, "fmt_str") {
                    if old_fmt_str_expr.is_some() {
                        warn!("multiple fmt_str marks inside argument {:?}", args[fmt_idx]);
                        return;
                    }
                    old_fmt_str_expr = Some(P(e.clone()));
                }
            });
            let mac = build_format_macro(
                "format_args",
                None,
                old_fmt_str_expr,
                &args[fmt_idx..],
                None,
            );
            let mut new_args = args[..fmt_idx].to_owned();
            new_args.push(mk().mac_expr(mac));

            *e = mk().id(st.transfer_marks(e.id)).call_expr(func, new_args)
        })
    }
}

fn build_format_macro(
    macro_name: &str,
    ln_macro_name: Option<&str>,
    old_fmt_str_expr: Option<P<Expr>>,
    fmt_args: &[P<Expr>],
    span: Option<Span>,
) -> MacCall {
    let old_fmt_str_expr = old_fmt_str_expr.unwrap_or_else(|| fmt_args[0].clone());

    info!("  found fmt str {:?}", old_fmt_str_expr);

    let mut ep = &old_fmt_str_expr;
    let lit = loop {
        // Peel off any casts and retrieve the inner string
        match ep.kind {
            ExprKind::Lit(ref l) => break l,
            ExprKind::Cast(ref e, _) | ExprKind::Type(ref e, _) => ep = e,
            // `e.as_ptr()` or `e.as_mut_ptr()` => e
            ExprKind::MethodCall(ref call)
                if call.args.is_empty()
                    && (call.seg.ident.as_str() == "as_ptr"
                        || call.seg.ident.as_str() == "as_mut_ptr") =>
            {
                ep = &call.receiver
            }
            _ => panic!("unexpected format string: {:?}", old_fmt_str_expr),
        }
    };
    let lit_kind = LitKind::from_token_lit(*lit).unwrap();
    let s = expect!([lit_kind]
        LitKind::Str(s, _) => (s.as_str() as &str).to_owned(),
        LitKind::ByteStr(ref b, _) => str::from_utf8(b).unwrap().to_owned());

    let mut new_s = String::with_capacity(s.len());
    let mut casts = HashMap::new();

    let mut idx = 0;
    Parser::new(&s, |piece| match piece {
        Piece::Text(s) => {
            // Find all occurrences of brace characters in `s`
            let mut brace_indices = s
                .match_indices('{')
                .chain(s.match_indices('}'))
                .collect::<Vec<_>>();
            brace_indices.sort();

            // Replace all "{" with "{{" and "}" with "}}"
            let mut last = 0;
            for (idx, brace) in brace_indices.into_iter() {
                new_s.push_str(&s[last..idx]);
                if brace == "{" {
                    new_s.push_str("{{");
                } else {
                    assert_eq!(brace, "}");
                    new_s.push_str("}}");
                }
                last = idx + 1;
            }
            new_s.push_str(&s[last..]);
        }
        Piece::Conv(c) => {
            c.push_spec(&mut new_s);
            c.add_casts(&mut idx, &mut casts);
        }
    })
    .parse();

    while new_s.ends_with('\0') {
        new_s.pop();
    }
    let macro_name = match ln_macro_name {
        // Format string ends with "\n", call println!/eprintln! versions instead
        Some(ln_macro_name) if new_s.ends_with('\n') => {
            new_s.pop();
            ln_macro_name
        }
        _ => macro_name,
    };

    let new_fmt_str_expr = mk().span(old_fmt_str_expr.span).lit_expr(&new_s);

    info!("old fmt str expr: {:?}", old_fmt_str_expr);
    info!("new fmt str expr: {:?}", new_fmt_str_expr);

    let mut macro_tts: Vec<TokenTree> = Vec::new();
    let expr_tt = |mut e: P<Expr>| {
        let span = e.span;
        e.span = DUMMY_SP;
        TokenTree::Token(
            Token {
                kind: TokenKind::Interpolated(Lrc::new(Nonterminal::NtExpr(e))),
                span,
            },
            Spacing::Alone,
        )
    };
    macro_tts.push(expr_tt(new_fmt_str_expr));
    for (i, arg) in fmt_args[1..].iter().enumerate() {
        if let Some(cast) = casts.get(&i) {
            let tt = expr_tt(cast.apply(arg.clone()));
            macro_tts.push(TokenTree::Token(
                Token {
                    kind: TokenKind::Comma,
                    span: DUMMY_SP,
                },
                Spacing::Alone,
            ));
            macro_tts.push(tt);
        }
    }
    let b = if let Some(span) = span {
        mk().span(span)
    } else {
        mk()
    };
    b.mac(
        vec![macro_name],
        macro_tts,
        rustc_ast::token::Delimiter::Parenthesis,
    )
}

/// # `convert_printfs` Command
///
/// Usage: `convert_printfs`
///
/// Marks: none
///
/// Converts each call to `printf(...)` and `fprintf(stderr, ...)` into
/// equivalent `print!`, `println!`, `eprint!` or `eprintln!` calls.
///
/// This command checks that the callees are foreign functions imported
/// using `extern "C"`, to make sure the caller is actually calling the libc
/// functions.  Items in an `extern` block are never name-mangled, so
/// `#[no_mangle]` is not required; the transpiler stopped emitting it on
/// these declarations, which used to make this command a no-op.
///
/// Example:
///
/// ```ignore
/// printf("Number: %d\n", 123);
/// ```
///
/// gets converted to:
///
/// ```ignore
/// print!("Number: {}\n", 123);
/// ```
pub struct ConvertPrintfs;

impl Transform for ConvertPrintfs {
    fn transform(&self, krate: &mut Crate, _st: &CommandState, cx: &RefactorCtxt) {
        let mut printf_defs = HashSet::<DefId>::new();
        let mut fprintf_defs = HashSet::<DefId>::new();
        let mut stderr_defs = HashSet::<DefId>::new();
        visit_nodes(krate, |fi: &ForeignItem| {
            match (fi.ident.as_str(), &fi.kind) {
                ("printf", ForeignItemKind::Fn(_)) => {
                    printf_defs.insert(cx.node_def_id(fi.id));
                }
                ("fprintf", ForeignItemKind::Fn(_)) => {
                    fprintf_defs.insert(cx.node_def_id(fi.id));
                }
                ("stderr", ForeignItemKind::Static(_)) => {
                    stderr_defs.insert(cx.node_def_id(fi.id));
                }
                _ => {}
            }
        });
        FlatMapNodes::visit(krate, |s: Stmt| match s.kind {
            StmtKind::Semi(ref expr) => {
                if let ExprKind::Call(ref f, ref args) = expr.kind {
                    if args.is_empty() {
                        return smallvec![s];
                    }
                    match (cx.try_resolve_expr(f), cx.try_resolve_expr(&args[0])) {
                        (Some(ref f_id), Some(ref arg0_id))
                            if fprintf_defs.contains(f_id) && stderr_defs.contains(arg0_id) =>
                        {
                            let mac = build_format_macro(
                                "eprint",
                                Some("eprintln"),
                                None,
                                &args[1..],
                                Some(expr.span),
                            );
                            return smallvec![mk().span(s.span).mac_stmt(mac)];
                        }
                        (Some(ref f_id), _) if printf_defs.contains(f_id) => {
                            let mac = build_format_macro(
                                "print",
                                Some("println"),
                                None,
                                &args[..],
                                Some(expr.span),
                            );
                            return smallvec![mk().span(s.span).mac_stmt(mac)];
                        }
                        _ => {}
                    };
                };
                smallvec![s]
            }
            _ => smallvec![s],
        })
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum CastType {
    Int(Length),
    Uint(Length),
    Usize,
    Char,
    Str,
    Float,
}

impl CastType {
    fn apply(&self, mut e: P<Expr>) -> P<Expr> {
        // Since these get passed to the new print! macros, they need to have spans,
        // and the spans need to match the original expressions
        // FIXME: should all the inner nodes have spans too???
        let span = e.span;
        e.span = DUMMY_SP;
        match *self {
            CastType::Int(_) => mk()
                .span(span)
                .cast_expr(e, mk().path_ty(self.as_rust_ty())),
            CastType::Uint(_) => mk()
                .span(span)
                .cast_expr(e, mk().path_ty(self.as_rust_ty())),
            CastType::Usize => mk().span(span).cast_expr(e, mk().ident_ty("usize")),
            CastType::Float => mk().span(span).cast_expr(e, mk().ident_ty("f64")),
            CastType::Char => {
                // e as u8 as char
                let e = mk().cast_expr(e, mk().ident_ty("u8"));
                mk().span(span).cast_expr(e, mk().ident_ty("char"))
            }
            CastType::Str => {
                // CStr::from_ptr(e as *const core::ffi::c_char).to_str().unwrap()
                let e = mk().cast_expr(e, mk().ptr_ty(mk().path_ty(vec!["core", "ffi", "c_char"])));
                let cs = mk().call_expr(
                    // TODO(kkysen) change `"std"` to `"core"` after `#![feature(core_c_str)]` is stabilized in `1.63.0`
                    mk().path_expr(vec!["std", "ffi", "CStr", "from_ptr"]),
                    vec![e],
                );
                let s = mk().method_call_expr(cs, "to_str", Vec::<P<Expr>>::new());
                let call = mk().method_call_expr(s, "unwrap", Vec::<P<Expr>>::new());
                let b = mk().unsafe_().block(vec![mk().expr_stmt(call)]);
                mk().span(span).block_expr(b)
            }
        }
    }

    /// The type to cast a `printf`/`fprintf` argument to.
    ///
    /// These mirror what the transpiler emits for the same C types
    /// (`c2rust-transpile/src/convert_type.rs`), so the rewritten call keeps
    /// compiling: the `core::ffi` names need no dependency, and only the
    /// `intmax_t`/`uintmax_t` names still come from `libc`, which the
    /// transpiler adds to the crate whenever it emits them.
    fn as_rust_ty(&self) -> Vec<&str> {
        match *self {
            CastType::Int(Length::None) => vec!["core", "ffi", "c_int"],
            CastType::Uint(Length::None) => vec!["core", "ffi", "c_uint"],
            CastType::Int(Length::Char) => vec!["core", "ffi", "c_schar"],
            CastType::Uint(Length::Char) => vec!["core", "ffi", "c_uchar"],
            CastType::Int(Length::Short) => vec!["core", "ffi", "c_short"],
            CastType::Uint(Length::Short) => vec!["core", "ffi", "c_ushort"],
            CastType::Int(Length::Long) => vec!["core", "ffi", "c_long"],
            CastType::Uint(Length::Long) => vec!["core", "ffi", "c_ulong"],
            CastType::Int(Length::LongLong) => vec!["core", "ffi", "c_longlong"],
            CastType::Uint(Length::LongLong) => vec!["core", "ffi", "c_ulonglong"],
            CastType::Int(Length::IntMax) => vec!["libc", "intmax_t"],
            CastType::Uint(Length::IntMax) => vec!["libc", "uintmax_t"],
            CastType::Int(Length::Size) => vec!["isize"],
            CastType::Uint(Length::Size) => vec!["usize"],
            CastType::Int(Length::PtrDiff) => vec!["isize"],
            _ => panic!("invalid length modifier type: {:?}", self),
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Length {
    None,
    Char,
    Short,
    Long,
    LongLong,
    IntMax,
    Size,
    PtrDiff,
    //TODO
    //LongDouble,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum ConvType {
    Int(Length),
    Uint(Length),
    /// Hexadecimal uint, maybe capitalized.
    Hex(Length, bool),
    Char,
    Str,
    Float,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Amount {
    Number(usize),
    NextArg,
}

#[derive(Clone, PartialEq, Eq, Debug)]
struct Conv {
    ty: ConvType,
    width: Option<Amount>,
    prec: Option<Amount>,
}

impl Conv {
    fn new() -> Conv {
        Conv {
            ty: ConvType::Int(Length::None),
            width: None,
            prec: None,
        }
    }

    fn add_casts(&self, idx: &mut usize, casts: &mut HashMap<usize, CastType>) {
        if self.width == Some(Amount::NextArg) {
            casts.insert(*idx, CastType::Usize);
            *idx += 1;
        }
        if self.prec == Some(Amount::NextArg) {
            casts.insert(*idx, CastType::Usize);
            *idx += 1;
        }

        let cast = match self.ty {
            ConvType::Int(len) => CastType::Int(len),
            ConvType::Uint(len) | ConvType::Hex(len, _) => CastType::Uint(len),
            ConvType::Char => CastType::Char,
            ConvType::Str => CastType::Str,
            ConvType::Float => CastType::Float,
        };

        casts.insert(*idx, cast);
        *idx += 1;
    }

    fn push_spec(&self, buf: &mut String) {
        buf.push_str("{:");

        if let Some(amt) = self.width {
            match amt {
                Amount::Number(n) => buf.push_str(&n.to_string()),
                Amount::NextArg => buf.push('*'),
            }
        }

        if let Some(amt) = self.prec {
            buf.push('.');
            match amt {
                Amount::Number(n) => buf.push_str(&n.to_string()),
                Amount::NextArg => buf.push('*'),
            }
        }

        match self.ty {
            ConvType::Hex(_, false) => buf.push('x'),
            ConvType::Hex(_, true) => buf.push('X'),
            _ => {}
        }

        buf.push('}');
    }
}

#[derive(Clone, PartialEq, Eq, Debug)]
enum Piece<'a> {
    Text(&'a str),
    Conv(Box<Conv>),
}

struct Parser<'a, F: FnMut(Piece)> {
    s: &'a str,
    sb: &'a [u8],
    pos: usize,
    callback: F,
}

impl<'a, F: FnMut(Piece)> Parser<'a, F> {
    fn new(s: &'a str, callback: F) -> Parser<'a, F> {
        Parser {
            s,
            sb: s.as_bytes(),
            pos: 0,
            callback,
        }
    }

    fn peek(&self) -> u8 {
        self.sb[self.pos]
    }
    fn skip(&mut self) {
        self.pos += 1;
    }

    /// Check if the next character is `c` and, if true, consume it
    fn eat(&mut self, c: u8) -> bool {
        if self.peek() == c {
            self.skip();
            true
        } else {
            false
        }
    }

    /// Try to advance to the next conversion specifier.  Return `true` if a conversion was found.
    fn next_conv(&mut self) -> bool {
        if let Some(conv_offset) = self.s[self.pos..].find('%') {
            if conv_offset > 0 {
                let conv_pos = self.pos + conv_offset;
                (self.callback)(Piece::Text(&self.s[self.pos..conv_pos]));
                self.pos = conv_pos;
            }
            true
        } else {
            false
        }
    }

    fn parse(&mut self) {
        while self.next_conv() {
            self.skip();
            let mut conv = Conv::new();

            if self.eat(b'%') {
                (self.callback)(Piece::Text("%"));
                continue;
            }

            if b'1' <= self.peek() && self.peek() <= b'9' || self.peek() == b'*' {
                conv.width = Some(self.parse_amount());
            }
            if self.eat(b'.') {
                conv.prec = Some(self.parse_amount());
            }
            conv.ty = self.parse_conv_type();
            (self.callback)(Piece::Conv(Box::new(conv)));
        }

        if self.pos < self.s.len() {
            (self.callback)(Piece::Text(&self.s[self.pos..]));
        }
    }

    fn parse_amount(&mut self) -> Amount {
        if self.eat(b'*') {
            return Amount::NextArg;
        }

        let start = self.pos;
        while b'0' <= self.peek() && self.peek() <= b'9' {
            self.skip();
        }
        let end = self.pos;

        Amount::Number(usize::from_str(&self.s[start..end]).unwrap())
    }

    fn parse_length(&mut self) -> Length {
        match self.peek() {
            b'h' => {
                self.skip();
                if self.eat(b'h') {
                    // %hhd
                    Length::Char
                } else {
                    Length::Short
                }
            }
            b'l' => {
                self.skip();
                if self.eat(b'l') {
                    // %lld
                    Length::LongLong
                } else {
                    Length::Long
                }
            }
            b'j' => {
                self.skip();
                Length::IntMax
            }
            b'z' => {
                self.skip();
                Length::Size
            }
            b't' => {
                self.skip();
                Length::PtrDiff
            }
            _ => Length::None,
        }
    }

    fn parse_conv_type(&mut self) -> ConvType {
        let len = self.parse_length();
        let c = self.peek() as char;
        self.skip();

        match c {
            'd' => ConvType::Int(len),
            'u' => ConvType::Uint(len),
            'x' => ConvType::Hex(len, false),
            'X' => ConvType::Hex(len, true),
            'c' => ConvType::Char,
            's' => ConvType::Str,
            'f' => ConvType::Float,
            _ => panic!("unrecognized conversion spec `{}`", c),
        }
    }
}

pub fn register_commands(reg: &mut Registry) {
    use super::mk;

    reg.register("convert_format_args", |_args| mk(ConvertFormatArgs));
    reg.register("convert_printfs", |_| mk(ConvertPrintfs));
}
