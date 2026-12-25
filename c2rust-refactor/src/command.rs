//! Command management and overall refactoring state.

use log::{info, warn};
use rustc_ast::ptr::P;
use rustc_ast::visit::Visitor;
use rustc_ast::{Crate, NodeId, CRATE_NODE_ID};
use rustc_ast::{Expr, Item, Pat, Stmt, Ty};
use rustc_data_structures::sync::Lrc;
use rustc_interface::interface;
use rustc_middle::ty::TyCtxt;
use rustc_session::config::Input;
use rustc_session::{self, Session};
use rustc_span::hygiene::{self, Transparency};
use rustc_span::source_map::SourceMap;
use rustc_span::{kw, Symbol, SyntaxContext};
use std::cell::{self, Cell, RefCell};
use std::collections::{HashMap, HashSet};
use std::io::Write;
use std::iter;
use std::process;
use std::sync::atomic::AtomicUsize;

use crate::ast_builder::IntoSymbol;
use crate::ast_manip::map_ast_into;
use crate::ast_manip::number_nodes::{
    number_nodes, number_nodes_with, reset_node_ids, NodeIdCounter,
};
use crate::ast_manip::AstSpanMaps;
use crate::ast_manip::{collect_comments, Comment, CommentMap};
use crate::ast_manip::{load_modules, remove_paren, ListNodeIds, MutVisit, Visit};
use crate::collapse::{remove_added_stmts, CollapseInfo};
use crate::driver::{self, Phase};
use crate::file_io::FileIO;
use crate::node_map::NodeMap;
use crate::rewrite;
use crate::rewrite::files;
use crate::span_fix;
use crate::RefactorCtxt;

fn update_dollar_crate_names(tcx: TyCtxt<'_>) {
    hygiene::update_dollar_crate_names(|ctxt: SyntaxContext| {
        let ctxt = ctxt.normalize_to_macro_rules();
        let mut marks = ctxt.marks().into_iter().rev().peekable();
        let mut defining_mark = None;

        while let Some(&(mark, transparency)) = marks.peek() {
            if transparency != Transparency::Opaque {
                break;
            }
            defining_mark = Some(mark);
            marks.next();
        }
        for (mark, transparency) in marks {
            if transparency != Transparency::SemiTransparent {
                break;
            }
            defining_mark = Some(mark);
        }

        defining_mark
            .and_then(|mark| mark.expn_data().macro_def_id)
            .filter(|def_id| !def_id.is_local())
            .map_or(kw::Crate, |def_id| tcx.crate_name(def_id.krate))
    });
}

/// Extra nodes that were parsed from strings while running a transformation pass.  During
/// rewriting, we'd like to reuse the original strings for these, rather than pretty-printing them.
///
/// For node_map and rewriting purposes, these nodes are treated as if they were part of the
/// original input AST.  We add identity entries to the node_map upon parsing them, just like we do
/// for the initial crate, and we place them in the "old nodes" table during rewriting.
#[derive(Clone, Default, Debug)]
struct ParsedNodes {
    exprs: Vec<P<Expr>>,
    pats: Vec<P<Pat>>,
    tys: Vec<P<Ty>>,
    stmts: Vec<Stmt>,
    items: Vec<P<Item>>,
}

impl ParsedNodes {
    fn append(&mut self, other: ParsedNodes) {
        self.exprs.extend(other.exprs);
        self.pats.extend(other.pats);
        self.tys.extend(other.tys);
        self.stmts.extend(other.stmts);
        self.items.extend(other.items);
    }
}

impl Visit for ParsedNodes {
    fn visit<'ast, V: Visitor<'ast, Result = ()>>(&'ast self, v: &mut V) {
        self.exprs.iter().for_each(|x| (**x).visit(v));
        self.pats.iter().for_each(|x| (**x).visit(v));
        self.tys.iter().for_each(|x| (**x).visit(v));
        self.stmts.iter().for_each(|x| x.visit(v));
        self.items.iter().for_each(|x| (**x).visit(v));
    }
}

pub type TyCtxtGeneration = Lrc<AtomicUsize>;

#[derive(Clone)]
pub struct GenerationalTyCtxt<'tcx>(TyCtxt<'tcx>, TyCtxtGeneration);

impl<'tcx> GenerationalTyCtxt<'tcx> {
    pub fn ty_ctxt(&self) -> TyCtxt<'tcx> {
        self.0
    }

    pub fn tcx_gen(&self) -> TyCtxtGeneration {
        Lrc::clone(&self.1)
    }
}

/// State available during a compiler run
struct DiskState {
    /// The original crate AST. This is used as the "old" AST when rewriting.
    /// This is always a real unexpanded AST, as it was loaded from disk, with
    /// full user-provided source text.
    orig_krate: Crate,

    /// Original comments from the parsed crate
    comment_map: CommentMap,
}

/// Stores the overall state of the refactoring process, which can be read and updated by
/// `Command`s.
pub struct RefactorState<'compiler> {
    config: interface::Config,
    compiler: &'compiler interface::Compiler,
    cmd_reg: Registry,
    file_io: Lrc<dyn FileIO + Sync + Send>,

    /// Original state of crate as parsed from disk, None if no commands have
    /// been run yet
    disk_state: Option<DiskState>,

    /// Mapping from `krate` IDs to `disk_state.orig_krate` IDs
    node_map: NodeMap,

    marks: HashSet<(NodeId, Symbol)>,

    /// Current crate after running commands, None if no commands have been run
    /// yet
    krate: Option<Crate>,

    /// New nodes parsed by commands
    parsed_nodes: ParsedNodes,

    /// Counter for assigning fresh `NodeId`s to newly parsed nodes (among others).
    ///
    /// It's important that this counter is preserved across `transform_crate` calls.  Parsed
    /// nodes' IDs stick around after the originating `transform_crate` ends: they remain in
    /// `parsed_nodes`, and they can be referenced by `node_map` as "old" IDs.  Preserving this
    /// counter ensures that every parsed node has a distinct `NodeId`.
    node_id_counter: NodeIdCounter,

    /// Commands run so far
    commands: Vec<String>,

    /// Generation number for TyCtxt references
    tcx_gen: TyCtxtGeneration,

    /// The callback owner must start a fresh compiler after a checkpoint.
    reload_requested: bool,
}

// fn parse_crate(queries: &interface::Compiler) -> Crate {
//     let mut krate = queries.parse().unwrap().take();
//     remove_paren(&mut krate);
//     number_nodes(&mut krate);
//     krate
// }

pub const FRESH_NODE_ID_START: u32 = 0x8000_0000;

impl DiskState {
    /// Initialization for a crate freshly parsed from disk
    fn new(
        krate: Crate,
        source_map: &SourceMap,
        session: &Session,
        node_map: &mut NodeMap,
    ) -> DiskState {
        // (Re)initialize `node_map` and `marks`.
        node_map.init(krate.list_node_ids().into_iter());
        // Special case: CRATE_NODE_ID doesn't actually appear anywhere in the AST.
        node_map.init(iter::once(CRATE_NODE_ID));

        // The newly loaded `krate` and reinitialized `node_map` reference none of the old
        // `parsed_nodes`.  That means we can reset the ID counter without risk of ID collisions.
        // let parsed_nodes = ParsedNodes::default();
        // let node_id_counter = NodeIdCounter::new(FRESH_NODE_ID_START);

        let comment_map = collect_comments(&krate, source_map, &session.psess);

        DiskState {
            orig_krate: krate,
            comment_map,
        }
    }
}

impl<'compiler> RefactorState<'compiler> {
    pub fn new(
        config: interface::Config,
        compiler: &'compiler interface::Compiler,
        cmd_reg: Registry,
        file_io: Lrc<dyn FileIO + Sync + Send>,
        marks: HashSet<(NodeId, Symbol)>,
    ) -> RefactorState<'compiler> {
        RefactorState {
            config,
            compiler,
            cmd_reg,
            file_io,
            marks,

            commands: vec![],

            disk_state: None,

            node_map: NodeMap::new(),

            krate: None,

            parsed_nodes: ParsedNodes::default(),

            node_id_counter: NodeIdCounter::new(FRESH_NODE_ID_START),

            tcx_gen: Lrc::new(AtomicUsize::new(1)),
            reload_requested: false,
        }
    }

    pub fn session(&self) -> &Session {
        &self.compiler.sess
    }

    pub fn source_map(&self) -> &SourceMap {
        self.session().source_map()
    }

    pub fn drain_commands(&mut self) -> Vec<String> {
        std::mem::take(&mut self.commands)
    }

    pub(crate) fn set_commands(&mut self, commands: Vec<String>) {
        self.commands = commands;
    }

    /// Request that the crate be reloaded from disk after a checkpoint.  The callback owner drops
    /// this `RefactorState`, keeping only its command registry, since we won't be rewriting with
    /// the previous `orig_krate` any more.  It then creates a new compiler, including a fresh
    /// `SourceMap`, before running the next command.  Keeping the old `SourceMap` would reuse
    /// stale file contents.
    fn request_reload(&mut self) {
        self.reload_requested = true;
        self.marks.clear();
    }

    pub(crate) fn reload_requested(&self) -> bool {
        self.reload_requested
    }

    pub(crate) fn into_registry(self) -> Registry {
        self.cmd_reg
    }

    /// Save the crate to disk, by writing out the new source text produced by rewriting.
    ///
    /// Note that we allow multiple calls to `save_crate` with no intervening reload.  The
    /// later `save_crate`s will simply keep using the original source text (even if it no longer
    /// matches the text on disk) as the basis for rewriting.
    pub fn save_crate(&mut self) {
        if self.krate.is_none() {
            return;
        }

        let disk_state = self.disk_state.as_ref().unwrap();
        let old = &disk_state.orig_krate;
        let new = self.krate.as_ref().unwrap();
        let node_id_map = self.node_map.clone().into_inner();

        self.file_io
            .save_marks(new, self.session().source_map(), &node_id_map, &self.marks)
            .unwrap();

        let rw = rewrite::rewrite(
            self.session(),
            old,
            new,
            &disk_state.comment_map,
            node_id_map,
            |map| {
                map_ast_into(&self.parsed_nodes, map);
            },
        );
        // Note that `rewrite_files_with` does not read any files from disk - it uses the
        // `SourceMap` to get files' original source text.
        files::rewrite_files_with(self.source_map(), &rw, &*self.file_io).unwrap();
    }

    pub fn transform_crate<F, R>(&mut self, phase: Phase, f: F) -> interface::Result<R>
    where
        F: FnOnce(&CommandState, &RefactorCtxt) -> R,
    {
        self.reset_diagnostics();

        let disk_state = &mut self.disk_state;
        let marks = &mut self.marks;
        let parsed_nodes = &mut self.parsed_nodes;
        let session = &self.compiler.sess;
        let source_map = session.source_map();
        let node_map = &mut self.node_map;
        let tcx_gen = &self.tcx_gen;
        let krate = &mut self.krate;
        let node_id_counter = &mut self.node_id_counter;

        // Initialize initial parsed crate if not previously parsed
        let disk_state = disk_state.get_or_insert_with(|| {
            let mut krate = rustc_interface::passes::parse(session);
            // Expand all the Unloaded modules ourselves
            // since rustc folded that operation into expansion
            load_modules(&mut krate, &session.psess, source_map);
            remove_paren(&mut krate);
            number_nodes(&mut krate);

            DiskState::new(krate, source_map, session, node_map)
        });

        // The newly loaded `krate` and reinitialized `node_map` reference
        // none of the old `parsed_nodes`.  That means we can reset the ID
        // counter without risk of ID collisions.
        let mut need_load = true;
        let mut cs = CommandState::new(
            krate.take().unwrap_or_else(|| {
                // The original crate already has all modules
                need_load = false;
                disk_state.orig_krate.clone()
            }),
            Phase::Phase1,
            marks.clone(),
            ParsedNodes::default(),
            node_id_counter.clone(),
        );

        // Expand all the Unloaded modules ourselves
        // since rustc folded that operation into expansion
        if need_load {
            load_modules(&mut cs.krate.borrow_mut(), &session.psess, source_map);
        }

        let unexpanded = cs.krate().clone();
        if phase != Phase::Phase1 {
            // We need all the `NodeId`s for rewriting,
            // so keep them for Phase 1 but let the compiler
            // replace them for the other phases
            reset_node_ids(&mut *cs.krate.borrow_mut());
        }

        // Immediately fix up the attr spans, since during expansion, any
        // `derive` attrs will be removed.
        span_fix::fix_attr_spans(&mut *cs.krate.borrow_mut());

        let result = if phase == Phase::Phase1 {
            span_fix::fix_format(cs.krate.get_mut());

            // Run the transform
            let result = f(&cs, &RefactorCtxt::new_phase_1(session));
            node_map.init(cs.new_parsed_node_ids.get_mut().drain(..));
            result
        } else {
            // Compile our current crate in place of the parse result.  There is no longer a
            // `parse` query whose result we could replace.
            let compiler_input = cs.krate().clone();
            rustc_interface::passes::create_and_enter_global_ctxt(
                self.compiler,
                compiler_input,
                |tcx| {
                    // Copy resolution data before HIR lowering consumes it.
                    let (expanded, max_node_id, partial_res_map, node_id_to_def_id, import_res_map) = {
                        let resolver = tcx.resolver_for_lowering().borrow();
                        (
                            resolver.1.as_ref().clone(),
                            resolver.0.next_node_id,
                            resolver.0.partial_res_map.clone(),
                            {
                                let nodes: Vec<_> = resolver
                                    .0
                                    .node_id_to_def_id
                                    .items()
                                    .map(|(&node, &def)| (node.as_u32(), def))
                                    .collect_stable_ord_by_key(|(node, _)| node);
                                nodes
                                    .into_iter()
                                    .map(|(node, def)| (NodeId::from_u32(node), def))
                                    .collect::<rustc_data_structures::fx::FxHashMap<_, _>>()
                            },
                            resolver.0.import_res_map.clone(),
                        )
                    };
                    let mut def_id_to_node_id = rustc_index::IndexVec::from_elem_n(
                        // The old resolver's reverse map used DUMMY_NODE_ID
                        // for synthetic definitions without an AST node.
                        rustc_ast::DUMMY_NODE_ID,
                        tcx.definitions_untracked().num_definitions(),
                    );
                    for (&node_id, &def_id) in &node_id_to_def_id {
                        def_id_to_node_id[def_id] = node_id;
                    }
                    cs.krate.replace(expanded);
                    remove_paren(cs.krate.get_mut());
                    remove_added_stmts(cs.krate.get_mut());
                    cs.phase = phase;
                    span_fix::fix_format(cs.krate.get_mut());
                    let expanded = cs.krate().clone();
                    let collapse_info =
                        CollapseInfo::collect(&unexpanded, &expanded, node_map, &cs);

                    // One extra step for Phase 3: run the analysis passes
                    let unused_unsafe_spans = if phase == Phase::Phase3 {
                        let (_, spans) =
                            crate::transform::retype::collect_unused_unsafe_spans(|| {
                                // This query used to return Err after type and
                                // borrow checking; it now raises FatalError at
                                // the same checkpoint. Keep the checked context
                                // available to transforms that handle ill-typed
                                // input. Compiler bugs still unwind normally.
                                rustc_driver::catch_fatal_errors(|| tcx.analysis(()))
                            });
                        spans
                    } else {
                        Vec::new()
                    };
                    let cx = RefactorCtxt::new_phase_2_3(
                        session,
                        max_node_id,
                        tcx,
                        partial_res_map,
                        node_id_to_def_id,
                        def_id_to_node_id,
                        import_res_map,
                        GenerationalTyCtxt(tcx, tcx_gen.clone()),
                        AstSpanMaps::new(&expanded),
                    )
                    .with_unused_unsafe_spans(unused_unsafe_spans);

                    // Run the transform
                    let result = f(&cs, &cx);
                    // rustc's hygiene tables outlive each `GlobalCtxt`. Resolve any contexts
                    // decoded while this one was active before its crate store is dropped, so
                    // the next command cannot interpret stale crate numbers.
                    update_dollar_crate_names(tcx);
                    node_map.init(cs.new_parsed_node_ids.get_mut().drain(..));
                    collapse_info.collapse(node_map, &cs);
                    result
                },
            )
        };

        for (node, comment) in cs.new_comments.get_mut().drain(..) {
            if let Some(node) = node_map.get(&node) {
                disk_state.comment_map.insert(*node, comment);
            } else {
                warn!("Could not create comment: {:?}", comment.lines);
            }
        }
        *marks = cs.marks.into_inner();
        parsed_nodes.append(cs.parsed_nodes.into_inner());
        *krate = Some(cs.krate.into_inner());
        *node_id_counter = cs.node_id_counter;
        Ok(result)
    }

    fn reset_diagnostics(&self) {
        // A fresh GlobalCtxt below owns each command's crate store, definitions,
        // HIR and query caches. The source map and symbol/hygiene tables must
        // survive so rewritten AST spans still refer to their original source.
        let _ = self.compiler.sess.dcx().emit_stashed_diagnostics();
        self.compiler.sess.dcx().flush_delayed();
        self.compiler.sess.dcx().reset_err_count();
    }

    pub fn run_typeck_loop<F>(&mut self, mut func: F) -> Result<(), &'static str>
    where
        F: FnMut(&mut Crate, &CommandState, &RefactorCtxt) -> TypeckLoopResult,
    {
        let func = &mut func;

        let mut result = None;
        while result.is_none() {
            self.transform_crate(Phase::Phase3, |st, cx| {
                match func(&mut st.krate_mut(), st, cx) {
                    TypeckLoopResult::Iterate => {}
                    TypeckLoopResult::Err(e) => {
                        result = Some(Err(e));
                    }
                    TypeckLoopResult::Finished => {
                        result = Some(Ok(()));
                    }
                }
            })
            .expect("Failed to run compiler");
        }
        result.unwrap()
    }

    pub fn clear_marks(&mut self) {
        self.marks.clear();
    }

    /// Invoke a registered command with the given command name and arguments.
    pub fn run<S: AsRef<str>>(&mut self, cmd_name: &str, args: &[S]) -> Result<(), String> {
        let args = args
            .iter()
            .map(|s| s.as_ref().to_owned())
            .collect::<Vec<_>>();
        info!("running command: {} {:?}", cmd_name, args);
        self.commands
            .push(args.iter().fold(cmd_name.to_string(), |mut s, arg| {
                s.push_str(arg);
                s
            }));

        let mut cmd = self.cmd_reg.get_command(cmd_name, &args).map_err(|mut e| {
            e.push_str("\nValid commands:");
            for c in self.cmd_reg.commands.keys() {
                e.push_str("\n\t");
                e.push_str(c);
            }
            e
        })?;
        cmd.run(self);
        Ok(())
    }

    pub fn marks(&self) -> &HashSet<(NodeId, Symbol)> {
        &self.marks
    }

    pub fn marks_mut(&mut self) -> &mut HashSet<(NodeId, Symbol)> {
        &mut self.marks
    }
}

pub enum TypeckLoopResult {
    Iterate,
    Err(&'static str),
    Finished,
}

/// Mutable state that can be modified by a "driver" command.  This is normally paired with a
/// `RefactorCtxt`, which contains immutable analysis results from the original input `Crate`.
pub struct CommandState {
    parsed_nodes: RefCell<ParsedNodes>,
    /// Counter for assigning fresh `NodeId`s to newly parsed nodes (among others).
    ///
    /// It's important that this counter is preserved across `transform_crate` calls.  Parsed
    /// nodes' IDs stick around after the originating `transform_crate` ends: they remain in
    /// `parsed_nodes`, and they can be referenced by `node_map` as "old" IDs.  Preserving this
    /// counter ensures that every parsed node has a distinct `NodeId`.
    node_id_counter: NodeIdCounter,

    /// The current crate AST.  This is used as the "new" AST when rewriting.
    /// This is always starts "unexpanded" - meaning either actually unexpanded,
    /// or expanded and then subsequently macro-collapsed.
    krate: RefCell<Crate>,

    /// The current compiler phase of the crate.
    phase: Phase,

    /// Current marks.  The `NodeId`s here refer to nodes in `krate`.
    marks: RefCell<HashSet<(NodeId, Symbol)>>,

    new_parsed_node_ids: RefCell<Vec<NodeId>>,

    new_comments: RefCell<Vec<(NodeId, Comment)>>,

    krate_changed: Cell<bool>,
    marks_changed: Cell<bool>,
}

impl CommandState {
    fn new(
        krate: Crate,
        phase: Phase,
        marks: HashSet<(NodeId, Symbol)>,
        parsed_nodes: ParsedNodes,
        node_id_counter: NodeIdCounter,
    ) -> CommandState {
        CommandState {
            krate: RefCell::new(krate),
            phase,
            marks: RefCell::new(marks),
            parsed_nodes: RefCell::new(parsed_nodes),
            new_parsed_node_ids: RefCell::new(Vec::new()),
            new_comments: RefCell::new(Vec::new()),

            krate_changed: Cell::new(false),
            marks_changed: Cell::new(false),

            node_id_counter,
        }
    }

    pub fn krate(&self) -> cell::Ref<Crate> {
        self.krate.borrow()
    }

    pub fn krate_mut(&self) -> cell::RefMut<Crate> {
        self.krate_changed.set(true);
        self.krate.borrow_mut()
    }

    pub fn map_krate<R, F: FnOnce(&mut Crate) -> R>(&self, func: F) -> R {
        func(&mut self.krate_mut())
    }

    pub fn krate_changed(&self) -> bool {
        self.krate_changed.get()
    }

    pub fn add_comment(&self, node: NodeId, comment: Comment) {
        self.new_comments.borrow_mut().push((node, comment));
    }

    pub fn marks(&self) -> cell::Ref<HashSet<(NodeId, Symbol)>> {
        self.marks.borrow()
    }

    pub fn marks_mut(&self) -> cell::RefMut<HashSet<(NodeId, Symbol)>> {
        self.marks_changed.set(true);
        self.marks.borrow_mut()
    }

    pub fn marked<S: IntoSymbol>(&self, id: NodeId, label: S) -> bool {
        self.marks().contains(&(id, label.into_symbol()))
    }

    pub fn add_mark<S: IntoSymbol>(&self, id: NodeId, label: S) {
        self.marks_mut().insert((id, label.into_symbol()));
    }

    pub fn remove_mark<S: IntoSymbol>(&self, id: NodeId, label: S) {
        self.marks_mut().remove(&(id, label.into_symbol()));
    }

    pub fn marks_changed(&self) -> bool {
        self.marks_changed.get()
    }

    pub fn node_id_counter(&self) -> &NodeIdCounter {
        &self.node_id_counter
    }

    /// Generate a fresh NodeId.
    pub fn next_node_id(&self) -> NodeId {
        self.node_id_counter.next()
    }

    /// Transfer marks on `old` to a fresh NodeId, and return that fresh NodeId.
    pub fn transfer_marks(&self, old: NodeId) -> NodeId {
        let new = self.next_node_id();

        let mut marks = self.marks_mut();
        let labels = marks
            .iter()
            .filter(|x| x.0 == old)
            .map(|x| x.1)
            .collect::<Vec<_>>();
        for label in labels {
            marks.remove(&(old, label));
            marks.insert((new, label));
        }

        new
    }

    fn process_parsed<T>(&self, x: &mut T)
    where
        T: MutVisit + ListNodeIds,
    {
        number_nodes_with(x, &self.node_id_counter);
        self.new_parsed_node_ids
            .borrow_mut()
            .extend(x.list_node_ids());
    }

    /// Parse an `Expr`, keeping the original `src` around for use during rewriting.
    pub fn parse_expr(&self, cx: &RefactorCtxt, src: &str) -> P<Expr> {
        let mut e = driver::parse_expr(cx.session(), src);
        self.process_parsed(&mut e);
        self.parsed_nodes.borrow_mut().exprs.push(e.clone());
        e
    }

    pub fn parse_items(&self, cx: &RefactorCtxt, src: &str) -> Vec<P<Item>> {
        let mut is = driver::parse_items(cx.session(), src);
        for i in &mut is {
            self.process_parsed(i);
            self.parsed_nodes.borrow_mut().items.push(i.clone());
        }
        is
    }

    // TODO: similar methods for other node types
    // TODO: check that parsed_node reuse works for expr and other non-seqitems

    pub fn into_inner(self) -> (Crate, HashSet<(NodeId, Symbol)>) {
        (self.krate.into_inner(), self.marks.into_inner())
    }
}

/// Implementation of a refactoring command.
pub trait Command {
    fn run(&mut self, state: &mut RefactorState);
}

/// A command builder is a function that takes some string arguments and produces a `Command`.
pub type Builder = dyn FnMut(&[String]) -> Box<dyn Command> + Send;

/// Tracks known refactoring command builders, and allows invoking them by name.
pub struct Registry {
    commands: HashMap<String, Box<Builder>>,
}

impl Registry {
    pub(crate) fn new() -> Registry {
        Registry {
            commands: HashMap::new(),
        }
    }

    pub fn register<B>(&mut self, name: &str, builder: B)
    where
        B: FnMut(&[String]) -> Box<dyn Command> + 'static + Send,
    {
        self.commands.insert(name.to_owned(), Box::new(builder));
    }

    pub fn get_command(&mut self, name: &str, args: &[String]) -> Result<Box<dyn Command>, String> {
        let builder = match self.commands.get_mut(name) {
            Some(command) => command,
            None => return Err(format!("Invalid command: {:#?}", name)),
        };
        Ok(builder(args))
    }
}

/// Wraps a `FnMut` to produce a `Command`.
pub struct FuncCommand<F>(pub F);

impl<F> Command for FuncCommand<F>
where
    F: FnMut(&mut RefactorState),
{
    fn run(&mut self, state: &mut RefactorState) {
        (self.0)(state);
    }
}

/// Wrap a `FnMut` to produce a command that invokes the `rustc` driver and operates over the
/// results.
pub struct DriverCommand<F>
where
    F: FnMut(&CommandState, &RefactorCtxt),
{
    func: F,
    phase: Phase,
}

impl<F> DriverCommand<F>
where
    F: FnMut(&CommandState, &RefactorCtxt),
{
    pub fn new(phase: Phase, func: F) -> DriverCommand<F> {
        DriverCommand { func, phase }
    }
}

impl<F> Command for DriverCommand<F>
where
    F: FnMut(&CommandState, &RefactorCtxt),
{
    fn run(&mut self, state: &mut RefactorState) {
        state
            .transform_crate(self.phase, |st, cx| (self.func)(st, cx))
            .expect("Failed to run compiler");
    }
}

/// # `commit` Command
///
/// Usage: `commit`
///
/// Write the current crate to disk (by rewriting the original source files), then
/// read it back in, clearing all mark.  This can be useful as a "checkpoint"
/// between two sets of transformations, if applying both sets of changes at once
/// proves to be too much for the rewriter.
///
/// This is only useful when the rewrite mode is `inplace`.  Otherwise the "write"
/// part of the operation won't actually change the original source files, and the
/// "read" part will revert the crate to its original form.
fn register_commit(reg: &mut Registry) {
    reg.register("commit", |args| {
        let git_commit = matches!(args.get(0), Some(arg) if arg == "git");
        Box::new(FuncCommand(move |rs: &mut RefactorState| {
            let clean = if git_commit {
                let result = process::Command::new("git")
                    .arg("status")
                    .arg("--porcelain")
                    .arg("--ignore-submodules=dirty")
                    .output()
                    .expect("Could not get git status");
                result.stdout.is_empty() && result.stderr.is_empty()
            } else {
                false
            };

            rs.save_crate();

            let mut commands = rs.drain_commands();
            let _ = commands.pop(); // remove commit command
            if git_commit && !commands.is_empty() {
                let commit_msg = format!(
                    "refactor {} {}",
                    match &rs.config.input {
                        Input::File(path) => path.display().to_string(),
                        Input::Str { name, .. } => name.prefer_local().to_string(),
                    },
                    commands.join("\n"),
                );
                if !clean {
                    warn!("Working tree is dirty, not committing");
                } else {
                    let mut git = process::Command::new("git")
                        .arg("commit")
                        .arg("--all")
                        .arg("--file=-") // read commit message from stdin
                        .stdin(process::Stdio::piped())
                        .spawn()
                        .expect("Could not execute git commit");
                    git.stdin
                        .as_mut()
                        .expect("failed to open stdin")
                        .write_all(commit_msg.as_bytes())
                        .expect("could not write commit message");
                    let status = git.wait().expect("Git did not terminate successfully");
                    if !status.success() {
                        warn!("Git commit was unsuccessful");
                    }
                }
            }

            rs.request_reload();
            rs.clear_marks();
        }))
    });

    reg.register("write", |_args| {
        Box::new(FuncCommand(|rs: &mut RefactorState| {
            rs.save_crate();
        }))
    });

    reg.register("dump_crate", |_args| {
        Box::new(FuncCommand(|rs: &mut RefactorState| {
            rs.transform_crate(Phase::Phase2, |st, _cx| {
                eprintln!("{:#?}", st.krate());
            })
            .unwrap();
        }))
    });

    reg.register("noop", |_args| {
        Box::new(FuncCommand(|rs: &mut RefactorState| {
            rs.transform_crate(Phase::Phase2, |_st, _cx| {}).unwrap();
        }))
    });
}

pub fn register_commands(reg: &mut Registry) {
    register_commit(reg);
}
