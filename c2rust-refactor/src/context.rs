use log::{trace, warn};
use std::collections::{HashMap, HashSet};
use std::ops::Deref;

use rustc_ast::node_id::NodeMap;
use rustc_ast::ptr::P;
use rustc_ast::{
    AssocItem, Expr, ExprKind, FnDecl, FnRetTy, ForeignItem, ForeignItemKind, Item, ItemKind,
    MetaItemInner, NodeId, Path, QSelf, UseTreeKind, VariantData, DUMMY_NODE_ID,
};
use rustc_data_structures::fx::{FxHashMap, FxHashSet};
use rustc_data_structures::unord::UnordMap;
use rustc_errors::{Diag, Level};
use rustc_hir::def::{DefKind, Namespace, PartialRes, PerNS, Res};
use rustc_hir::def_id::{CrateNum, DefId, LocalDefId};
use rustc_hir::{self as hir, BodyId, HirId, Node};
use rustc_index::IndexVec;
use rustc_middle::hir::{map as hir_map, nested_filter};
use rustc_middle::ty::{
    self, EarlyBinder, FnSig, GenericArgKind, GenericArgs, PolyFnSig, Region, Ty, TyCtxt, TyKind,
};
use rustc_session::config::CrateType;
use rustc_session::Session;
use rustc_span::{sym, Span, Symbol};
use smallvec::{smallvec, SmallVec};

use crate::ast_builder::mk;
use crate::ast_manip::{
    child_slot, AstEquiv, AstSpanMaps, NodeContextKey, NodeSpan, SpanNodeKind, StructuralContext,
};
use crate::command::{GenerationalTyCtxt, TyCtxtGeneration};
use crate::reflect;
use crate::{expect, match_or};

/// Driver context.  Contains all available analysis results as of the current compiler phase.
///
/// Accessor methods will panic if the requested results are not available.
#[derive(Clone)]
pub struct RefactorCtxt<'a, 'tcx: 'a> {
    sess: &'a Session,
    unused_unsafe_spans: FxHashSet<Span>,

    map: Option<HirMap<'tcx>>,
    tcx: Option<GenerationalTyCtxt<'tcx>>,
}

impl<'a, 'tcx> RefactorCtxt<'a, 'tcx> {
    pub fn new(
        sess: &'a Session,
        map: Option<HirMap<'tcx>>,
        tcx: Option<GenerationalTyCtxt<'tcx>>,
    ) -> Self {
        Self {
            sess,
            map,
            tcx,
            unused_unsafe_spans: FxHashSet::default(),
        }
    }
}

impl RefactorCtxt<'_, '_> {
    pub(crate) fn with_unused_unsafe_spans(mut self, spans: Vec<Span>) -> Self {
        self.unused_unsafe_spans = spans.into_iter().collect();
        self
    }

    pub fn is_unused_unsafe_block(&self, hir_id: HirId) -> bool {
        let hir::Node::Block(block) = self.ty_ctxt().hir_node(hir_id) else {
            return false;
        };
        let head = self.sess.source_map().guess_head_span(block.span);
        self.unused_unsafe_spans.contains(&head)
    }
}

type SpanToHirMap = FxHashMap<NodeSpan, HirId>;
type ContextToHirMap = FxHashMap<(NodeSpan, NodeContextKey), HirId>;

struct SpanToHirMapper<'def, 'hir> {
    tcx: TyCtxt<'hir>,
    def_id_to_node_id: &'def IndexVec<LocalDefId, NodeId>,
    span_to_hir_map: SpanToHirMap,
    /// Secondary lookup keyed by (span, structural context) for span-colliding nodes
    context_to_hir_map: ContextToHirMap,
    /// Tracks block/owner/child-slot stacks while walking the HIR
    ctx: StructuralContext<HirId>,
}

/// The old callers used an empty, user-facing ParamEnv: retain opaque types
/// rather than revealing their hidden representations during refactoring.
pub(crate) fn empty_typing_env<'tcx>() -> rustc_middle::ty::TypingEnv<'tcx> {
    rustc_middle::ty::TypingEnv {
        typing_mode: rustc_middle::ty::TypingMode::non_body_analysis(),
        param_env: rustc_middle::ty::ParamEnv::empty(),
    }
}

/// Preserve fallible lookups for AST nodes that were not lowered into HIR.
fn find_hir_node(tcx: TyCtxt<'_>, id: HirId) -> Option<Node<'_>> {
    tcx.opt_hir_owner_nodes(id.owner.def_id)?
        .nodes
        .get(id.local_id)
        .map(|entry| entry.node)
}

fn hir_id_to_span(id: HirId, tcx: TyCtxt) -> Option<NodeSpan> {
    use SpanNodeKind::*;
    let ns = match find_hir_node(tcx, id) {
        Some(Node::Param(param)) => Some(NodeSpan::new(param.span, Param)),
        Some(Node::Item(item)) => Some(NodeSpan::new(item.span, Item)),
        Some(Node::ForeignItem(foreign_item)) => {
            Some(NodeSpan::new(foreign_item.span, ForeignItem))
        }
        Some(Node::TraitItem(trait_item)) => Some(NodeSpan::new(trait_item.span, AssocItem)),
        Some(Node::ImplItem(impl_item)) => Some(NodeSpan::new(impl_item.span, AssocItem)),
        Some(Node::Variant(variant)) => Some(NodeSpan::new(variant.span, Variant)),
        Some(Node::Field(field)) => Some(NodeSpan::new(field.span, FieldDef)),
        Some(Node::AnonConst(_)) => None,
        Some(Node::Expr(expr)) => {
            if matches!(expr.kind, hir::ExprKind::Path(..)) {
                Some(NodeSpan::new(expr.span, PathExpr))
            } else {
                Some(NodeSpan::new(expr.span, Expr))
            }
        }
        Some(Node::Stmt(stmt)) => Some(NodeSpan::new(stmt.span, Stmt)),
        // Intentionally skip PathSegment to avoid collisions
        Some(Node::PathSegment(_)) => None,
        Some(Node::Ty(ty)) => Some(NodeSpan::new(ty.span, Ty)),
        // We do not have a SpanNodeKind for certain nodes
        Some(Node::AssocItemConstraint(_)) => None,
        Some(Node::TraitRef(_)) => None,
        Some(Node::ExprField(field)) => Some(NodeSpan::new(field.span, ExprField)),
        Some(Node::PatField(field)) => Some(NodeSpan::new(field.span, PatField)),
        Some(Node::Pat(pat)) => Some(NodeSpan::new(pat.span, Pat)),
        Some(Node::Arm(arm)) => Some(NodeSpan::new(arm.span, Arm)),
        Some(Node::Block(block)) => Some(NodeSpan::new(block.span, Block)),
        Some(Node::LetStmt(local)) => Some(NodeSpan::new(local.span, Local)),
        Some(Node::Ctor(_)) => None,
        Some(Node::Lifetime(_)) => None,
        Some(Node::GenericParam(_)) => None,
        Some(Node::Crate(item)) => Some(NodeSpan::new(item.spans.inner_span, Crate)),
        Some(Node::Infer(_)) => None,
        // These HIR-only nodes have no counterpart in the AST span-key schema.
        // Descendants are still visited and retain their own mappings.
        Some(
            Node::ConstBlock(_)
            | Node::ConstArg(_)
            | Node::OpaqueTy(_)
            | Node::WherePredicate(_)
            | Node::PreciseCapturingNonLifetimeArg(_)
            | Node::Synthetic
            | Node::Err(_),
        ) => None,
        None => None,
    };

    // Filter out dummy spans
    ns.filter(|ns| !ns.span.is_dummy())
}

/// Extract identifier symbol from HIR nodes for additional disambiguation
fn hir_id_to_symbol(id: HirId, tcx: TyCtxt) -> Option<rustc_span::Symbol> {
    match find_hir_node(tcx, id) {
        Some(Node::Expr(expr)) => match &expr.kind {
            hir::ExprKind::Path(hir::QPath::Resolved(_, path)) => {
                path.segments.last().map(|seg| seg.ident.name)
            }
            _ => None,
        },
        Some(Node::Pat(pat)) => match &pat.kind {
            hir::PatKind::Binding(_, _, ident, _) => Some(ident.name),
            _ => None,
        },
        _ => None,
    }
}

impl<'def, 'hir> SpanToHirMapper<'def, 'hir> {
    fn new(tcx: TyCtxt<'hir>, def_id_to_node_id: &'def IndexVec<LocalDefId, NodeId>) -> Self {
        Self {
            tcx,
            def_id_to_node_id,
            span_to_hir_map: Default::default(),
            context_to_hir_map: Default::default(),
            ctx: StructuralContext::default(),
        }
    }

    fn into_maps(self) -> (SpanToHirMap, ContextToHirMap) {
        (self.span_to_hir_map, self.context_to_hir_map)
    }

    fn current_owner_node_id(&self) -> Option<NodeId> {
        let owner = self.ctx.current_owner()?;
        let def_id = owner.owner.def_id;
        self.def_id_to_node_id.get(def_id).copied()
    }

    fn visit_child<F>(&mut self, slot: u16, visit_fn: F)
    where
        F: FnOnce(&mut Self),
    {
        self.ctx.push_child(slot);
        visit_fn(self);
        self.ctx.pop_child();
    }

    fn insert_mapping(&mut self, id: HirId) {
        if let Some(ns) = hir_id_to_span(id, self.tcx) {
            let _old_id = self.span_to_hir_map.insert(ns, id);

            // Rebuild the context fingerprint that the AST side recorded for the matching NodeId
            let symbol = hir_id_to_symbol(id, self.tcx);

            let mut context = self.ctx.current_context();
            if let Some(stmt_idx) = self.ctx.current_stmt_index() {
                context = context.with_stmt_index(stmt_idx);
            }
            if context.owner.is_none() {
                if let Some(owner) = self.current_owner_node_id() {
                    context = context.with_owner(Some(owner));
                }
            }
            if let Some(sym) = symbol {
                context = context.with_symbol(Some(sym));
            }

            let _old_context_id = self.context_to_hir_map.insert((ns, context), id);
        }
    }
}

impl<'def, 'hir> hir::intravisit::Visitor<'hir> for SpanToHirMapper<'def, 'hir> {
    type NestedFilter = nested_filter::OnlyBodies;

    fn nested_visit_map(&mut self) -> Self::Map {
        self.tcx.hir()
    }

    fn visit_id(&mut self, id: HirId) {
        self.insert_mapping(id);
    }

    fn visit_item(&mut self, item: &'hir hir::Item<'hir>) {
        self.visit_id(item.hir_id());
        self.ctx.push_owner(item.hir_id());
        hir::intravisit::walk_item(self, item);
        self.ctx.pop_owner();
    }

    fn visit_impl_item(&mut self, item: &'hir hir::ImplItem<'hir>) {
        self.visit_id(item.hir_id());
        self.ctx.push_owner(item.hir_id());
        hir::intravisit::walk_impl_item(self, item);
        self.ctx.pop_owner();
    }

    fn visit_trait_item(&mut self, item: &'hir hir::TraitItem<'hir>) {
        self.visit_id(item.hir_id());
        self.ctx.push_owner(item.hir_id());
        hir::intravisit::walk_trait_item(self, item);
        self.ctx.pop_owner();
    }

    fn visit_foreign_item(&mut self, item: &'hir hir::ForeignItem<'hir>) {
        self.visit_id(item.hir_id());
        self.ctx.push_owner(item.hir_id());
        hir::intravisit::walk_foreign_item(self, item);
        self.ctx.pop_owner();
    }

    fn visit_block(&mut self, block: &'hir hir::Block<'hir>) {
        // Record block mapping before descending so NodeId-based queries can find this block.
        self.visit_id(block.hir_id);
        // Keep track of the active block to fold the statement index into the context key.
        self.ctx.push_block(block.hir_id);

        // Manually walk statements to track indices
        for stmt in block.stmts {
            self.visit_stmt(stmt);
            self.ctx.next_stmt();
        }

        // Visit the trailing expression if present
        if let Some(expr) = block.expr {
            self.visit_expr(expr);
        }

        self.ctx.pop_block();
    }

    fn visit_expr(&mut self, expr: &'hir hir::Expr<'hir>) {
        // Insert mapping for this expression first
        self.visit_id(expr.hir_id);

        // Note: HIR Expr doesn't have attrs field (attributes are on items/stmts)

        // Enumerate only those expression kinds whose AST and HIR shapes line up exactly.
        // The slot values must stay in lockstep with `child_slot` so that both sides compute
        // the same `NodeContextKey`.
        match &expr.kind {
            hir::ExprKind::Struct(..) => {
                hir::intravisit::walk_expr(self, expr);
            }
            hir::ExprKind::Tup(exprs) => {
                for (i, elem) in exprs.iter().enumerate() {
                    self.visit_child(child_slot::tuple_elem(i), |this| {
                        this.visit_expr(elem);
                    });
                }
            }
            hir::ExprKind::Array(exprs) => {
                for (i, elem) in exprs.iter().enumerate() {
                    self.visit_child(child_slot::array_elem(i), |this| {
                        this.visit_expr(elem);
                    });
                }
            }
            hir::ExprKind::Binary(_, lhs, rhs) => {
                self.visit_child(child_slot::BINARY_LHS, |this| {
                    this.visit_expr(lhs);
                });
                self.visit_child(child_slot::BINARY_RHS, |this| {
                    this.visit_expr(rhs);
                });
            }
            hir::ExprKind::Unary(_, operand) => {
                self.visit_child(child_slot::UNARY_OPERAND, |this| {
                    this.visit_expr(operand);
                });
            }
            hir::ExprKind::Call(callee, args) => {
                self.visit_child(child_slot::CALL_CALLEE, |this| {
                    this.visit_expr(callee);
                });
                for (i, arg) in args.iter().enumerate() {
                    self.visit_child(child_slot::call_arg(i), |this| {
                        this.visit_expr(arg);
                    });
                }
            }
            hir::ExprKind::MethodCall(segment, recv, args, _span) => {
                // Visit the method name/generics (PathSegment)
                self.visit_path_segment(segment);
                self.visit_child(child_slot::METHOD_RECEIVER, |this| {
                    this.visit_expr(recv);
                });
                for (i, arg) in args.iter().enumerate() {
                    let slot = child_slot::method_arg(i);
                    self.visit_child(slot, |this| {
                        this.visit_expr(arg);
                    });
                }
            }
            _ => {
                // Let the default walker recurse for every other expression kind.  Lowering
                // rewrites those shapes (e.g. `if` introduces wrapper expressions, matches add
                // guard nodes), so any slot assignments we invent here would disagree with the
                // AST-side enumeration and we'd be back to unresolved NodeId lookups.  The
                // default walker still records spans for all descendants; we simply omit the
                // fragile structural fingerprint.
                hir::intravisit::walk_expr(self, expr);
            }
        }
    }
}

#[derive(Clone)]
pub struct HirMap<'hir> {
    tcx: TyCtxt<'hir>,
    map: hir_map::Map<'hir>,

    /// Next NodeId after the crate. Needed to validate NodeIds used with the
    /// map.
    max_node_id: NodeId,

    node_id_to_def_id: FxHashMap<NodeId, LocalDefId>,
    def_id_to_node_id: IndexVec<LocalDefId, NodeId>,
    import_res_map: NodeMap<PerNS<Option<Res<NodeId>>>>,
    hir_id_to_def_id: FxHashMap<HirId, LocalDefId>,
    partial_res_map: UnordMap<NodeId, PartialRes>,

    span_to_hir_map: SpanToHirMap,
    /// Tie-breaker map keyed by (span, NodeContextKey) for nodes that share spans
    context_to_hir_map: ContextToHirMap,
    ast_span_maps: AstSpanMaps,
}

impl<'hir> HirMap<'hir> {
    pub fn new(
        max_node_id: NodeId,
        tcx: TyCtxt<'hir>,
        partial_res_map: UnordMap<NodeId, PartialRes>,
        node_id_to_def_id: FxHashMap<NodeId, LocalDefId>,
        def_id_to_node_id: IndexVec<LocalDefId, NodeId>,
        import_res_map: NodeMap<PerNS<Option<Res<NodeId>>>>,
        ast_span_maps: AstSpanMaps,
    ) -> Self {
        let map = tcx.hir();
        // `hir::Map::opt_local_def_id` used to provide this reverse lookup.  In
        // the current HIR representation, owner and non-owner definitions are
        // both recorded in the crate's `owners` table, so rebuild the complete
        // map here.  Looking only at `id.owner` loses definitions such as enum
        // variants, fields, and generic parameters, which share their item's
        // owner but have distinct `LocalDefId`s.
        let mut hir_id_to_def_id = FxHashMap::default();
        for (def_id, owner) in map.krate().owners.iter_enumerated() {
            let hir_id = match *owner {
                hir::MaybeOwner::Owner(_) => HirId::make_owner(def_id),
                hir::MaybeOwner::NonOwner(hir_id) => hir_id,
                hir::MaybeOwner::Phantom => continue,
            };
            let old = hir_id_to_def_id.insert(hir_id, def_id);
            debug_assert!(old.is_none(), "multiple definitions for {hir_id:?}");
        }

        let mut mapper = SpanToHirMapper::new(tcx, &def_id_to_node_id);
        map.visit_all_item_likes_in_crate(&mut mapper);
        let (span_to_hir_map, context_to_hir_map) = mapper.into_maps();

        Self {
            tcx,
            map,
            max_node_id,
            partial_res_map,
            node_id_to_def_id,
            def_id_to_node_id,
            import_res_map,
            hir_id_to_def_id,
            span_to_hir_map,
            context_to_hir_map,
            ast_span_maps,
        }
    }
}

// Core RefactorCtxt accessors
impl<'a, 'tcx> RefactorCtxt<'a, 'tcx> {
    #[inline]
    pub fn session(&self) -> &'a Session {
        self.sess
    }

    #[inline]
    pub fn hir_map(&self) -> &HirMap<'tcx> {
        self.map
            .as_ref()
            .expect("hir map is not available in this context (requires phase 2)")
    }

    #[inline]
    pub fn ty_ctxt(&self) -> TyCtxt<'tcx> {
        self.tcx
            .as_ref()
            .expect("ty ctxt is not available in this context (requires phase 3)")
            .ty_ctxt()
    }

    #[inline]
    pub fn tcx_gen(&self) -> TyCtxtGeneration {
        self.tcx
            .as_ref()
            .expect("ty ctxt is not available in this context (requires phase 3)")
            .tcx_gen()
    }

    #[inline]
    pub fn has_ty_ctxt(&self) -> bool {
        self.tcx.is_some()
    }
}

// Other context API methods
impl<'a, 'tcx> RefactorCtxt<'a, 'tcx> {
    pub fn make_diagnostic(&self, level: Level, message: &str) -> Diag<'a, ()> {
        match level {
            Level::Warning => self.sess.dcx().struct_warn(message.to_owned()),
            Level::Error => Diag::new(self.sess.dcx(), Level::Error, message.to_owned()),
            Level::Note => self.sess.dcx().struct_note(message.to_owned()),
            _ => panic!("Cannot construct diagnostic for level {:?}", level),
        }
    }

    /// Get the `ty::Ty` computed for a node.
    pub fn node_type(&self, id: NodeId) -> Ty<'tcx> {
        let hir_id = self.hir_map().node_to_hir_id(id);
        if let Some(def_id) = self.hir_map().opt_local_def_id(hir_id) {
            return self.def_type(def_id.to_def_id());
        }
        // Anonymous constants, such as array lengths, have their own typeck results.
        let owner = self.ty_ctxt().hir().enclosing_body_owner(hir_id);
        let tables = self.ty_ctxt().typeck(owner);
        tables.node_type(hir_id)
    }

    pub fn opt_node_type(&self, id: NodeId) -> Option<Ty<'tcx>> {
        let hir_id = self.hir_map().opt_node_to_hir_id(id)?;
        if let Some(def_id) = self.hir_map().opt_local_def_id(hir_id) {
            return Some(self.def_type(def_id.to_def_id()));
        }
        let parent = self.hir_map().get_parent_item(hir_id);
        if !self.ty_ctxt().has_typeck_results(parent) {
            return None;
        }
        let tables = self.ty_ctxt().typeck(parent);
        let hir_id = self.hir_map().opt_node_to_hir_id(id)?;
        tables.node_type_opt(hir_id)
    }

    /// Get the `ty::Ty` computed for a node, taking into account any
    /// adjustments that were applied.
    pub fn adjusted_node_type(&self, id: NodeId) -> Ty<'tcx> {
        self.opt_adjusted_node_type(id)
            .unwrap_or_else(|| panic!("adjusted node type unavailable for {:?}", id))
    }

    pub fn opt_adjusted_node_type(&self, id: NodeId) -> Option<Ty<'tcx>> {
        let hir_id = self.hir_map().opt_node_to_hir_id(id)?;
        if let Some(def_id) = self.hir_map().opt_local_def_id(hir_id) {
            return Some(self.def_type(def_id.to_def_id()));
        }
        let parent = self.hir_map().get_parent_item(hir_id);
        if !self.ty_ctxt().has_typeck_results(parent) {
            return None;
        }
        let tables = self.ty_ctxt().typeck(parent);
        if let Some(adj) = tables
            .adjustments()
            .get(hir_id)
            .and_then(|adjs| adjs.last())
        {
            Some(adj.target)
        } else {
            tables.node_type_opt(hir_id)
        }
    }

    pub fn def_type(&self, id: DefId) -> Ty<'tcx> {
        self.ty_ctxt().type_of(id).instantiate_identity()
    }

    /// Build a `Path` referring to a particular def.  This method returns an
    /// absolute path when possible.
    pub fn def_path(&self, id: DefId) -> Path {
        reflect::reflect_def_path(self.ty_ctxt(), id).1
    }

    pub fn def_qpath(&self, id: DefId) -> (Option<P<QSelf>>, Path) {
        reflect::reflect_def_path(self.ty_ctxt(), id)
    }

    /// Obtain the `DefId` of a definition node, such as a `fn` item.
    pub fn node_def_id(&self, id: NodeId) -> DefId {
        match self.hir_map().find(id) {
            // TODO: is the switch from Binding to Pat correct?
            Some(Node::Pat(_)) => {
                let hir_id = self.hir_map().node_to_hir_id(id);
                self.node_def_id(
                    self.hir_map()
                        .hir_to_node_id(self.hir_map().get_parent_node(hir_id)),
                )
            }
            Some(Node::Item(item)) => item.owner_id.def_id.to_def_id(),
            _ => self.hir_map().local_def_id_from_node_id(id).to_def_id(),
        }
    }

    pub fn res_to_hir_id(&self, res: &hir::def::Res) -> Option<hir::HirId> {
        match res {
            Res::Def(_, did) | Res::SelfCtor(did) => did
                .as_local()
                .map(|ldid| self.hir_map().local_def_id_to_hir_id(ldid)),
            Res::Local(id) => Some(*id),

            Res::PrimTy(_)
            | Res::SelfTyParam { .. }
            | Res::SelfTyAlias { .. }
            | Res::ToolMod
            | Res::NonMacroAttr(_)
            | Res::Err => None,
        }
    }

    pub fn try_resolve_expr_to_hid(&self, e: &Expr) -> Option<hir::HirId> {
        self.try_resolve_expr_hir(e)
            .or_else(|| {
                if self.has_ty_ctxt() {
                    self.try_resolve_node_type_dep(e.id)
                } else {
                    None
                }
            })
            .and_then(|def| {
                if let Some(def_id) = def.opt_def_id().and_then(DefId::as_local) {
                    Some(self.hir_map().local_def_id_to_hir_id(def_id))
                } else if let Res::Local(hir_id) = def {
                    Some(hir_id)
                } else {
                    None
                }
            })
    }

    pub fn try_resolve_expr(&self, e: &Expr) -> Option<DefId> {
        if let Some(def) = self.try_resolve_expr_hir(e) {
            return def.opt_def_id();
        }

        if self.has_ty_ctxt() {
            // Only try the type_dependent_defs fallback on Path exprs.  Other expr kinds,
            // particularly MethodCall, can show up in type_dependent_defs, and we don't want to
            // wrongly treat those as path-like.
            if let ExprKind::Path(..) = e.kind {
                if let Some(def) = self.try_resolve_node_type_dep(e.id) {
                    return def.opt_def_id();
                }
            }
        }

        None
    }

    /// Get the target `DefId` of a path expr.
    pub fn resolve_expr(&self, e: &Expr) -> DefId {
        self.try_resolve_expr(e)
            .unwrap_or_else(|| panic!("expr does not resolve to a def: {:?}", e))
    }

    pub fn try_resolve_ty(&self, t: &rustc_ast::Ty) -> Option<DefId> {
        if let Some(def) = self.try_resolve_ty_hir(t) {
            return def.opt_def_id();
        }

        if self.has_ty_ctxt() {
            if let rustc_ast::TyKind::Path(..) = t.kind {
                if let Some(def) = self.try_resolve_node_type_dep(t.id) {
                    return def.opt_def_id();
                }
            }
        }

        None
    }

    /// Get the target `DefId` of a path ty.
    pub fn resolve_ty(&self, t: &rustc_ast::Ty) -> DefId {
        self.try_resolve_ty(t)
            .unwrap_or_else(|| panic!("ty does not resolve to a def: {:?}", t))
    }

    pub fn opt_callee(&self, e: &Expr) -> Option<DefId> {
        self.opt_callee_info(e).and_then(|info| info.def_id)
    }

    /// Get the `DefId` of the function or method being called by a `Call` or `MethodCall` expr.
    pub fn callee(&self, e: &Expr) -> DefId {
        self.opt_callee(e).expect("callee: expr is not a call")
    }

    pub fn opt_callee_info(&self, e: &Expr) -> Option<CalleeInfo<'tcx>> {
        if e.id == DUMMY_NODE_ID {
            return None;
        }
        let tcx = self.ty_ctxt();
        let hir_map = self.hir_map();

        let hir_id = hir_map.node_to_hir_id(e.id);
        let parent = hir_map.get_parent_item(hir_id);
        let parent_body = match_or!([hir_map.maybe_body_owned_by(parent)]
                                    Some(x) => x; return None);
        let tables = tcx.typeck_body(parent_body);

        let mut def_id = None;
        let poly_sig;
        let mut substs = None;

        // Note this method gets used inside `fold_illtyped_exprs`, which means the tcx may be in a
        // more-or-less bad state due type errors.  We try really hard here to return `None`
        // instead of panicking when weird stuff happens.

        match e.kind {
            ExprKind::Call(ref func, _) => {
                let call_hir_id = hir_map.node_to_hir_id(e.id);
                let func_hir_id = hir_map.node_to_hir_id(func.id);

                // (1) Overloaded calls (FnOnce, etc).  These are special in two ways.  First, all
                // the information about the callee is attached to the Call expr itself, not the
                // func.  And second, it uses the special "rust-call" ABI where arguments are
                // gathered up and passed in a single tuple.
                //
                // We detect this case by the presence of a type-dependent def on the Call.
                if let Some(Ok((kind, func_def_id))) = tables.type_dependent_defs().get(call_hir_id)
                {
                    if !crate::matches!([kind] DefKind::Fn, DefKind::AssocFn) {
                        warn!("overloaded call dispatches to non-fnlike def {:?}", kind);
                        return None;
                    }
                    def_id = Some(*func_def_id);
                    poly_sig = tcx.fn_sig(*func_def_id);
                    substs = tables.node_args_opt(call_hir_id);
                // TODO: adjust for rust-call ABI
                } else {
                    let func_hir = expect!([hir_map.find(func.id)] Some(hir::Node::Expr(e)) => e);

                    // (2) Function pointers.  We have to check for this first because it's
                    // possible that `func` might be a normal or type-dependent path to a
                    // fnptr-typed static or const item.
                    //
                    // We use the adjusted type here in case an `&fn()` got auto-derefed in order
                    // to make the call.
                    if let Some(&TyKind::FnPtr(sig, hdr)) =
                        tables.expr_ty_adjusted_opt(func_hir).map(|ty| ty.kind())
                    {
                        poly_sig = EarlyBinder::bind(sig.with(hdr));
                    // No substs.  fn ptrs can't be generic over anything but late-bound
                    // regions, and late-bound regions don't show up in the substs.

                    // (3) Type-dependent function (`S::f()`).  Unlike the next case, these don't
                    // get fully resolved until typeck, so the results are recorded differently.
                    } else if let Some(Ok((kind, func_def_id))) =
                        tables.type_dependent_defs().get(func_hir_id)
                    {
                        if !crate::matches!([kind] DefKind::Fn, DefKind::AssocFn) {
                            warn!("type-dep call dispatches to non-fnlike def {:?}", kind);
                            return None;
                        }
                        def_id = Some(*func_def_id);
                        poly_sig = tcx.fn_sig(*func_def_id);
                        substs = tables.node_args_opt(func_hir_id);

                    // (4) Ordinary function call (`f()`).
                    } else if let Some(func_def_id) = self.try_resolve_expr(func) {
                        def_id = Some(func_def_id);
                        poly_sig = tcx.fn_sig(func_def_id);
                        substs = tables.node_args_opt(func_hir_id);
                    } else {
                        // Failed to resolve.  Probably a really bad type error somewhere.
                        warn!("failed to resolve call expr {:?}", e);
                        return None;
                    }
                }
            }

            ExprKind::MethodCall(..) => {
                // These cases are much simpler - just get the method definition from
                // type_dependent_defs.
                let hir_id = hir_map.node_to_hir_id(e.id);
                if let Some(Ok((kind, func_def_id))) = tables.type_dependent_defs().get(hir_id) {
                    if !crate::matches!([kind] DefKind::Fn, DefKind::AssocFn) {
                        warn!("type-dep call dispatches to non-fnlike def {:?}", kind);
                        return None;
                    }
                    def_id = Some(*func_def_id);
                    poly_sig = tcx.fn_sig(*func_def_id);
                    substs = tables.node_args_opt(hir_id);
                } else {
                    return None;
                }
            }

            _ => return None,
        }

        let poly_sig = poly_sig.instantiate_identity();
        let unsubst_fn_sig = tcx.instantiate_bound_regions_with_erased(poly_sig);
        let fn_sig = if let Some(substs) = substs {
            tcx.instantiate_and_normalize_erasing_regions(
                substs,
                empty_typing_env(),
                EarlyBinder::bind(unsubst_fn_sig),
            )
        } else {
            tcx.normalize_erasing_regions(empty_typing_env(), unsubst_fn_sig)
        };

        Some(CalleeInfo {
            fn_sig,
            poly_sig,
            def_id,
            substs,
        })
    }

    pub fn opt_callee_fn_sig(&self, e: &Expr) -> Option<FnSig<'tcx>> {
        self.opt_callee_info(e).map(|info| info.fn_sig)
    }

    pub fn try_resolve_expr_hir(&self, e: &Expr) -> Option<Res> {
        if let Some(res) = self.hir_map().opt_ast_res(e.id) {
            return Some(res);
        }
        let node = match_or!([self.hir_map().find(e.id)] Some(x) => x;
                             return None);
        let e = match_or!([node] hir::Node::Expr(e) => e;
                          return None);
        let qpath = match_or!([e.kind] hir::ExprKind::Path(ref q) => q;
                              return None);
        let path = match_or!([*qpath] hir::QPath::Resolved(_, ref path) => path;
                             return None);
        Some(path.res)
    }

    pub fn try_resolve_ty_hir(&self, t: &rustc_ast::Ty) -> Option<Res> {
        if let Some(res) = self.hir_map().opt_ast_res(t.id) {
            return Some(res);
        }
        let node = match_or!([self.hir_map().find(t.id)] Some(x) => x;
                             return None);
        let t = match_or!([node] hir::Node::Ty(t) => t;
                          return None);
        let qpath = match_or!([t.kind] hir::TyKind::Path(ref q) => q;
                              return None);
        let path = match_or!([*qpath] hir::QPath::Resolved(_, ref path) => path;
                             return None);
        Some(path.res)
    }

    pub fn try_resolve_pat_hir(&self, p: &rustc_ast::Pat) -> Option<Res> {
        if let Some(res) = self.hir_map().opt_ast_res(p.id) {
            return Some(res);
        }
        let node = match_or!([self.hir_map().find(p.id)] Some(x) => x;
                             return None);
        let p = match_or!([node] hir::Node::Pat(p) => p;
                          return None);
        let qpath = match p.kind {
            hir::PatKind::Path(ref q)
            | hir::PatKind::Struct(ref q, ..)
            | hir::PatKind::TupleStruct(ref q, ..) => q,
            _ => return None,
        };
        let path = match_or!([*qpath] hir::QPath::Resolved(_, ref path) => path;
                             return None);
        Some(path.res)
    }

    /// Try to resolve a node as a reference to a type-dependent definition, like `Vec::new` (a.k.a.
    /// `<Vec>::new`) or `<Vec as IntoIterator>::into_iter`.
    ///
    /// Note that this method doesn't look up the node itself, so it can return results even for
    /// non-path nodes (unlike `try_resolve_expr/ty_hir`).
    pub fn try_resolve_node_type_dep(&self, id: NodeId) -> Option<Res> {
        let hir_map = self.hir_map();
        let tcx = self.ty_ctxt();

        let hir_id = hir_map.opt_node_to_hir_id(id)?;
        let parent = hir_map.get_parent_item(hir_id);
        let parent_body = match_or!([hir_map.maybe_body_owned_by(parent)]
                                    Some(x) => x; return None);
        let tables = tcx.typeck_body(parent_body);

        let tdd = tables.type_dependent_defs();
        let def = match_or!([tdd.get(hir_id)] Some(x) => x; return None);
        def.ok().map(|(kind, id)| Res::Def(kind, id))
    }

    /// Attempt to resolve a `Use` item id to the `hir::Path` of the imported
    /// item. The given item _must_ be a `Use`.
    pub fn resolve_use_id(&self, id: NodeId) -> &hir::UsePath {
        let hir_node = self
            .hir_map()
            .find(id)
            .unwrap_or_else(|| panic!("Couldn't find HIR node for {:?}", id));
        let hir_item = expect!([hir_node] hir::Node::Item(i) => i);
        expect!([&hir_item.kind] hir::ItemKind::Use(path, _) => path)
    }

    /// Attempt to resolve a `Use` item id to the `hir::Path` of the imported
    /// item. The given item _must_ be a `Use`.
    pub fn try_resolve_use_id(&self, id: NodeId) -> Option<&hir::UsePath> {
        let hir_node = self.hir_map().find(id)?;
        let hir_item = expect!([hir_node] hir::Node::Item(i) => i);
        let path = expect!([&hir_item.kind] hir::ItemKind::Use(path, _) => path);
        Some(path)
    }

    /// Return every resolution of a simple import, paired with the namespace
    /// in which rustc resolved it.
    ///
    /// The old HIR keeps only one of these resolutions on `hir::Path::res`,
    /// while the resolver map retains all three.  Keep the resolver's
    /// type/value/macro ordering so callers never have to infer a namespace
    /// from the selected HIR resolution.
    pub fn resolved_imports(&self, id: NodeId) -> SmallVec<[(Namespace, Res<NodeId>); 3]> {
        let Some(resolutions) = self.hir_map().import_res_map.get(&id) else {
            return smallvec![];
        };
        let mut result = SmallVec::new();
        for (namespace, resolution) in [
            (Namespace::TypeNS, &resolutions.type_ns),
            (Namespace::ValueNS, &resolutions.value_ns),
            (Namespace::MacroNS, &resolutions.macro_ns),
        ] {
            if let Some(resolution) = resolution {
                if !matches!(resolution, Res::Err) {
                    result.push((namespace, *resolution));
                }
            }
        }
        result
    }

    /// Return every resolution of a simple AST `use`, including resolutions
    /// stored under the supplemental NodeIds used by the old lowering shape.
    pub fn resolved_imports_for_item(
        &self,
        item: &Item,
    ) -> SmallVec<[(Namespace, Res<NodeId>); 3]> {
        let tree = match &item.kind {
            ItemKind::Use(tree) => tree,
            _ => return smallvec![],
        };
        if matches!(tree.kind, UseTreeKind::Simple(_)) {
            self.resolved_imports(item.id)
        } else {
            smallvec![]
        }
    }

    /// Compare two items for type compatibility under the C definition.
    ///
    /// If `match_vis` is `true`, the visibility of all `struct`/`enum`/`union`
    /// fields (i.e. if they are `pub`) must match between the two items.
    pub fn compatible_types(&self, item1: &Item, item2: &Item, match_vis: bool) -> bool {
        TypeCompare::new(self).compatible_types(item1, item2, match_vis)
    }

    /// Compare two function declarations for equivalent argument and return types,
    /// ignoring argument names.
    pub fn compatible_fn_prototypes(&self, decl1: &FnDecl, decl2: &FnDecl) -> bool {
        TypeCompare::new(self).compatible_fn_prototypes(decl1, decl2)
    }

    /// Compare two ty function signatures for equivalent argument and return
    /// types, ignoring argument names.
    pub fn compatible_fn_sigs(&self, sig1: &FnSig<'tcx>, sig2: &FnSig<'tcx>) -> bool {
        TypeCompare::new(self).compatible_fn_sigs(sig1, sig2)
    }

    /// Compare two Defs for structural equivalence, ignoring names.
    pub fn structural_eq_defs(&self, did1: DefId, did2: DefId) -> bool {
        TypeCompare::new(self).structural_eq_defs(did1, did2, false)
    }

    /// Compare two Tys for structural equivalence, ignoring names and visibility.
    pub fn structural_eq_tys(&self, ty1: Ty<'tcx>, ty2: Ty<'tcx>) -> bool {
        TypeCompare::new(self).structural_eq_tys(ty1, ty2)
    }

    /// Compare two Tys for structural equivalence, ignoring names but matching visibility.
    pub fn structural_eq_tys_with_vis(&self, ty1: Ty<'tcx>, ty2: Ty<'tcx>) -> bool {
        TypeCompare::new(self).structural_eq_tys_with_vis(ty1, ty2)
    }

    /// Are we refactoring an executable crate?
    pub fn is_executable(&self) -> bool {
        self.ty_ctxt()
            .crate_types()
            .contains(&CrateType::Executable)
    }

    /// Return every namespace the given item occupies.
    ///
    /// A simple `use` may resolve in the type, value, and macro namespaces at
    /// once. Most other named items occupy exactly one namespace. Results
    /// preserve rustc's type/value/macro order and contain no duplicates. An
    /// empty result means the item does not occupy a tracked namespace.
    pub fn item_namespaces(&self, item: &Item) -> SmallVec<[Namespace; 3]> {
        match &item.kind {
            ItemKind::Use(tree) => {
                // Nested uses should be already split apart
                if let UseTreeKind::Nested { .. } = &tree.kind {
                    smallvec![]
                } else {
                    self.resolved_imports_for_item(item)
                        .into_iter()
                        .map(|(namespace, _)| namespace)
                        .collect()
                }
            }

            // Extern headers cannot contain impls
            ItemKind::Impl(..) => smallvec![],

            ItemKind::ForeignMod(_) => smallvec![],

            ItemKind::Static(..) | ItemKind::Const(..) | ItemKind::Fn(..) => {
                smallvec![Namespace::ValueNS]
            }

            // Tuple and unit structs occupy both namespaces: the type itself and its constructor.
            ItemKind::Struct(VariantData::Tuple(..) | VariantData::Unit(..), _) => {
                smallvec![Namespace::TypeNS, Namespace::ValueNS]
            }

            _ => smallvec![Namespace::TypeNS],
        }
    }

    pub fn foreign_item_namespace(&self, item: &ForeignItem) -> Option<Namespace> {
        match &item.kind {
            ForeignItemKind::Fn(..) | ForeignItemKind::Static(..) => Some(Namespace::ValueNS),
            ForeignItemKind::TyAlias(..) => Some(Namespace::TypeNS),
            ForeignItemKind::MacCall(..) => None,
        }
    }

    /// Is this definition visible outside its translation unit?
    pub fn is_exported_def(&self, id: DefId) -> bool {
        match self.hir_map().get_if_local(id) {
            Some(Node::Item(item)) => match &item.kind {
                hir::ItemKind::Static(..) | hir::ItemKind::Const(..) | hir::ItemKind::Fn(..) => {
                    self.ty_ctxt()
                        .hir()
                        .attrs(item.hir_id())
                        .iter()
                        .any(|attr| {
                            attr.has_name(sym::no_mangle) || attr.has_name(sym::export_name)
                        })
                }
                _ => true,
            },
            _ => true,
        }
    }

    pub fn crate_defs(&self) -> Vec<DefId> {
        self.ty_ctxt()
            .crates(())
            .iter()
            .copied()
            .map(CrateNum::as_def_id)
            .collect()
    }
}

// Forwarding of HIR map queries so that we make sure to validate the NodeId, if
// applicable, first. We only validate the NodeId if the method returns an
// Option. If it can panic, it will just panic on an invalid NodeId.
impl<'hir> HirMap<'hir> {
    fn opt_ast_res(&self, id: NodeId) -> Option<Res> {
        self.partial_res_map
            .get(&id)?
            .full_res()?
            .apply_id(|id| self.opt_node_to_hir_id(id).ok_or(()))
            .ok()
    }

    /// Map a crate NodeId to HirId, if possible. Only accepts NodeIds that were
    /// in the originally parsed crate.
    #[inline]
    pub fn opt_node_to_hir_id(&self, id: NodeId) -> Option<HirId> {
        if id > self.max_node_id {
            return None;
        }

        if let Some(ldid) = self.node_id_to_def_id.get(&id) {
            return Some(self.tcx.local_def_id_to_hir_id(*ldid));
        }

        if let Some(node_span) = self.ast_span_maps.node_id_to_span_map.get(&id) {
            if let Some(context_key) = self.ast_span_maps.node_id_to_context_map.get(&id) {
                let key = (*node_span, context_key.clone());
                if let Some(hir_id) = self.context_to_hir_map.get(&key) {
                    // Both maps keep only the last node inserted under each key, so several
                    // same-span siblings (e.g. the signature types of a derived `fn eq`) can
                    // collapse into one entry.  Only trust the lookup if `id` is the node the
                    // AST side kept for this key; any other node shares the fingerprint with
                    // the winner, and the HirId we found belongs to that winner, not to it.
                    if self.ast_span_maps.context_to_node_id_map.get(&key) == Some(&id) {
                        return Some(*hir_id);
                    }
                    return None;
                }
            }
            // Same winner check as above, for the span-only fallback map.
            if self.ast_span_maps.span_to_node_id_map.get(node_span) == Some(&id) {
                return self.span_to_hir_map.get(node_span).copied();
            }
        }

        None
    }

    #[inline]
    pub fn node_to_hir_id(&self, id: NodeId) -> HirId {
        self.opt_node_to_hir_id(id).unwrap_or_else(|| {
            let span = self.ast_span_maps.node_id_to_span_map.get(&id).copied();
            let ctx = self.ast_span_maps.node_id_to_context_map.get(&id).cloned();
            panic!(
                "Could not find an HIR id for NodeId {:?}; span={:?}, context={:?}",
                id, span, ctx
            )
        })
    }

    /// Retrieves the `Node` corresponding to `id`, returning `None` if cannot be found.
    pub fn find(&self, id: NodeId) -> Option<Node<'hir>> {
        self.opt_node_to_hir_id(id)
            .and_then(|hir_id| find_hir_node(self.tcx, hir_id))
    }

    pub fn find_by_hir_id(&self, id: HirId) -> Option<Node<'hir>> {
        find_hir_node(self.tcx, id)
    }

    pub fn opt_local_def_id_from_node_id(&self, id: NodeId) -> Option<LocalDefId> {
        self.node_id_to_def_id.get(&id).copied()
    }

    pub fn local_def_id_from_node_id(&self, id: NodeId) -> LocalDefId {
        self.opt_local_def_id_from_node_id(id)
            .unwrap_or_else(|| panic!("Could not find a LocalDefId for NodeId: {:?}", id))
    }

    pub fn hir_to_node_id(&self, id: HirId) -> NodeId {
        let ns = hir_id_to_span(id, self.tcx);
        if let Some(id) = ns.and_then(|ns| self.ast_span_maps.span_to_node_id_map.get(&ns)) {
            return *id;
        }

        // TODO: consult `context_to_node_id_map` using the structural fingerprint recorded by
        // `SpanToHirMapper`.  Falling straight back to `opt_local_def_id` still conflates siblings
        // that share a span (e.g. derive helpers), so HIR -> NodeId lookups remain lossy until we
        // thread the same context key through this path.  Today `hir_to_node_id` feeds
        // `transform::lifetime_analysis` (panic if the mapped AST node is the wrong kind),
        // `analysis::mark_related_types` (marks land on the wrong `NodeId`), and
        // `transform::retype` (changed-def rewrites miss their targets) among others, so the missing
        // fingerprint shows up whenever macro/derive expansions give several HIR nodes the same span.
        self.opt_local_def_id(id)
            .and_then(|id| self.def_id_to_node_id.get(id))
            .copied()
            .unwrap_or_else(|| panic!("Could not find a NodeId for HirId: {:?}", id))
    }

    pub fn local_def_id_to_node_id(&self, id: LocalDefId) -> NodeId {
        self.def_id_to_node_id[id]
    }

    pub fn as_local_node_id(&self, id: DefId) -> Option<NodeId> {
        id.as_local().map(|ldid| self.def_id_to_node_id[ldid])
    }

    pub fn get_if_local(&self, id: DefId) -> Option<Node<'hir>> {
        self.map.get_if_local(id)
    }

    pub fn get_parent_item(&self, id: HirId) -> LocalDefId {
        self.map.get_parent_item(id).def_id
    }

    pub fn body_owned_by(&self, id: LocalDefId) -> BodyId {
        self.map.body_owned_by(id).id()
    }

    pub fn span(&self, id: HirId) -> Span {
        self.map.span(id)
    }

    pub fn expect_expr(&self, id: HirId) -> &'hir hir::Expr<'hir> {
        self.map.expect_expr(id)
    }

    pub fn get_parent_node(&self, id: HirId) -> HirId {
        self.tcx.parent_hir_id(id)
    }

    pub fn opt_local_def_id(&self, id: HirId) -> Option<LocalDefId> {
        self.hir_id_to_def_id.get(&id).copied()
    }

    pub fn maybe_body_owned_by(&self, id: LocalDefId) -> Option<BodyId> {
        self.map.maybe_body_owned_by(id).map(|body| body.id())
    }

    pub fn body(&self, id: BodyId) -> &'hir hir::Body<'hir> {
        self.map.body(id)
    }

    pub fn local_def_id(&self, id: HirId) -> LocalDefId {
        self.opt_local_def_id(id)
            .unwrap_or_else(|| panic!("HirId is not a definition: {:?}", id))
    }

    pub fn local_def_id_to_hir_id(&self, def_id: LocalDefId) -> HirId {
        self.tcx.local_def_id_to_hir_id(def_id)
    }
}

#[derive(Clone, Debug)]
pub struct CalleeInfo<'tcx> {
    /// The final signature used at the call site, after substituting in type and region arguments.
    pub fn_sig: FnSig<'tcx>,

    /// The un-substituted signature of the callee.
    pub poly_sig: PolyFnSig<'tcx>,

    /// The DefId of the function or method being called.  If the callee is a fn pointer, this is
    /// `None`.
    pub def_id: Option<DefId>,

    /// The type and region arguments that were substituted in at the call site.
    pub substs: Option<&'tcx GenericArgs<'tcx>>,
}

type DefMapping = HashMap<DefId, DefId>;

pub struct TypeCompare<'a, 'tcx: 'a, 'b> {
    cx: &'a RefactorCtxt<'a, 'tcx>,

    /// Mapping from old DefId to new DefId for defs that have been replaced
    /// after types were resolved.
    def_mapping: Option<&'b DefMapping>,
}

impl<'a, 'tcx, 'b> TypeCompare<'a, 'tcx, 'b> {
    pub fn new(cx: &'a RefactorCtxt<'a, 'tcx>) -> Self {
        Self {
            cx,
            def_mapping: None,
        }
    }

    pub fn new_with_mapping(cx: &'a RefactorCtxt<'a, 'tcx>, def_mapping: &'b DefMapping) -> Self {
        Self {
            cx,
            def_mapping: Some(def_mapping),
        }
    }

    /// Compare two items for type compatibility under the C definition.
    ///
    /// If `match_vis` is `true`, the visibility of all `struct`/`enum`/`union`
    /// fields (i.e. if they are `pub`) must match between the two items.
    pub fn compatible_types(&self, item1: &Item, item2: &Item, match_vis: bool) -> bool {
        use rustc_ast::ItemKind::*;
        match (&item1.kind, &item2.kind) {
            (Impl(impl1), Impl(impl2)) => {
                if impl1.items.len() != impl2.items.len() {
                    return false;
                }

                (impl1.items.iter())
                    .zip(impl2.items.iter())
                    .all(|(item1, item2)| self.compatible_assoc_items(item1, item2, match_vis))
            }

            // * Assure that these two items are in fact of the same type, just to be safe.
            (TyAlias(ta1), TyAlias(ta2)) => {
                match (
                    self.cx.opt_node_type(item1.id),
                    self.cx.opt_node_type(item2.id),
                ) {
                    (Some(ty1), Some(ty2)) => {
                        if match_vis {
                            self.structural_eq_tys_with_vis(ty1, ty2)
                        } else {
                            self.structural_eq_tys(ty1, ty2)
                        }
                    }
                    _ => {
                        // TODO: handle type aliases in traits; for now we don't
                        // care about them because C2Rust does not emit traits
                        let ty1 = expect!([ta1.ty] Some(ref ty) => ty.deref());
                        let ty2 = expect!([ta2.ty] Some(ref ty) => ty.deref());

                        if ta1.generics.params.is_empty() && ta2.generics.params.is_empty() {
                            // TODO: compare the other fields
                            self.structural_eq_ast_tys(ty1, ty2, match_vis)
                                && ta1.defaultness.unnamed_equiv(&ta2.defaultness)
                        } else {
                            // FIXME: handle generics (we don't need to for now)
                            false
                        }
                    }
                }
            }

            (Const(ci1), Const(ci2)) => {
                match (
                    self.cx.opt_node_type(item1.id),
                    self.cx.opt_node_type(item2.id),
                ) {
                    (Some(ty1), Some(ty2)) => {
                        self.structural_eq_tys(ty1, ty2)
                            && ci1.expr.unnamed_equiv(&ci2.expr)
                            && ci1.defaultness.unnamed_equiv(&ci2.defaultness)
                    }
                    _ => {
                        self.structural_eq_ast_tys(&ci1.ty, &ci2.ty, match_vis)
                            && ci1.expr.unnamed_equiv(&ci2.expr)
                            && ci1.defaultness.unnamed_equiv(&ci2.defaultness)
                    }
                }
            }

            (Use(_), Use(_)) => panic!("We should have already handled the use statement case"),

            (Struct(variant1, _), Struct(variant2, _))
            | (Union(variant1, _), Union(variant2, _)) => {
                if !item1.ident.unnamed_equiv(&item2.ident) {
                    return false;
                }
                if let Struct(..) = &item1.kind {
                    // Ensure all field names are equivalent
                    for (field1, field2) in variant1.fields().iter().zip(variant2.fields().iter()) {
                        if !field1.ident.unnamed_equiv(&field2.ident) {
                            return false;
                        }
                    }
                } else {
                    // Union field names are not required to be in the same order
                    for field1 in variant1.fields() {
                        let matching_field = variant2
                            .fields()
                            .iter()
                            .find(|field2| field1.ident.unnamed_equiv(&field2.ident));
                        if matching_field.is_none() {
                            return false;
                        }
                    }
                }
                match (
                    self.cx.opt_node_type(item1.id),
                    self.cx.opt_node_type(item2.id),
                ) {
                    (Some(ty1), Some(ty2)) => {
                        if match_vis {
                            self.structural_eq_tys_with_vis(ty1, ty2)
                        } else {
                            self.structural_eq_tys(ty1, ty2)
                        }
                    }
                    _ => 'match_fields: {
                        if variant1.fields().len() != variant2.fields().len() {
                            break 'match_fields false;
                        }

                        let mut fields = variant1.fields().iter().zip(variant2.fields().iter());
                        fields.all(|(field1, field2)| {
                            // TODO: either Visibility or VisibilityKind should implement
                            // PartialEq; until then, the closest we have is `is_pub`
                            if match_vis && field1.vis.kind.is_pub() != field2.vis.kind.is_pub() {
                                return false;
                            }

                            self.structural_eq_ast_tys(&field1.ty, &field2.ty, match_vis)
                        })
                    }
                }
            }

            (Enum(enum1, _), Enum(enum2, _)) => {
                let variants = enum1.variants.iter().zip(enum2.variants.iter());
                let mut fields = variants.flat_map(|(variant1, variant2)| {
                    variant1
                        .data
                        .fields()
                        .iter()
                        .zip(variant2.data.fields().iter())
                });
                fields.all(|(field1, field2)| {
                    if match_vis && field1.vis.kind.is_pub() != field2.vis.kind.is_pub() {
                        return false;
                    }

                    match (
                        self.cx.opt_node_type(field1.id),
                        self.cx.opt_node_type(field2.id),
                    ) {
                        (Some(ty1), Some(ty2)) => ty1 == ty2,
                        _ => false,
                    }
                })
            }

            _ => {
                if self.cx.item_namespaces(item1).contains(&Namespace::TypeNS)
                    && self.cx.item_namespaces(item2).contains(&Namespace::TypeNS)
                {
                    if let (Some(ty1), Some(ty2)) = (
                        self.cx.opt_node_type(item1.id),
                        self.cx.opt_node_type(item2.id),
                    ) {
                        if match_vis {
                            return self.structural_eq_tys_with_vis(ty1, ty2);
                        } else {
                            return self.structural_eq_tys(ty1, ty2);
                        }
                    }
                }

                // Fall back on AST equivalence for other items
                item1.unnamed_equiv(item2)
            }
        }
    }

    pub fn compatible_assoc_items(
        &self,
        item1: &AssocItem,
        item2: &AssocItem,
        match_vis: bool,
    ) -> bool {
        use rustc_ast::AssocItemKind::*;

        // Unlike for regular items, associated items must also match by name.
        if item1.ident.as_str() != item2.ident.as_str() {
            return false;
        }

        match (&item1.kind, &item2.kind) {
            (Const(const1), Const(const2)) => match (
                self.cx.opt_node_type(item1.id),
                self.cx.opt_node_type(item2.id),
            ) {
                (Some(ty1), Some(ty2)) => {
                    self.structural_eq_tys(ty1, ty2)
                        && const1.expr.unnamed_equiv(&const2.expr)
                        && const1.defaultness.unnamed_equiv(&const2.defaultness)
                }
                _ => {
                    self.structural_eq_ast_tys(&const1.ty, &const2.ty, match_vis)
                        && const1.expr.unnamed_equiv(&const2.expr)
                        && const1.defaultness.unnamed_equiv(&const2.defaultness)
                }
            },

            _ => false,
        }
    }

    /// Compare two function declarations for equivalent argument and return types,
    /// ignoring argument names.
    pub fn compatible_fn_prototypes(&self, decl1: &FnDecl, decl2: &FnDecl) -> bool {
        // `zip` below stops at the shorter parameter list, so the lengths have
        // to be compared separately. Otherwise a declaration is compatible
        // with any other one that merely extends it, which is exactly the
        // shape an unprototyped `int f()` and a prototyped `int f(int)` take
        // after translation. A trailing `...` is a `CVarArgs` parameter, so
        // this covers a variadic/non-variadic mismatch too.
        if decl1.inputs.len() != decl2.inputs.len() {
            return false;
        }

        let mut args = decl1.inputs.iter().zip(decl2.inputs.iter());
        if !args.all(|(arg1, arg2)| self.structural_eq_ast_tys(&arg1.ty, &arg2.ty, true)) {
            return false;
        }

        // We assume we're dealing with function declaration prototypes, not
        // closures, so the default return type is ()
        let unit_ty = mk().tuple_ty::<P<rustc_ast::Ty>>(vec![]);
        let ty1 = match &decl1.output {
            FnRetTy::Default(..) => &unit_ty,
            FnRetTy::Ty(ty) => ty,
        };
        let ty2 = match &decl2.output {
            FnRetTy::Default(..) => &unit_ty,
            FnRetTy::Ty(ty) => ty,
        };

        self.structural_eq_ast_tys(ty1, ty2, true)
    }

    /// Compare two ty function signatures for equivalent argument and return
    /// types, ignoring argument names.
    pub fn compatible_fn_sigs(&self, sig1: &FnSig<'tcx>, sig2: &FnSig<'tcx>) -> bool {
        if sig1.inputs().len() != sig2.inputs().len() {
            return false;
        }

        if sig1.c_variadic != sig2.c_variadic {
            return false;
        }

        for (&arg_ty1, &arg_ty2) in sig1.inputs().iter().zip(sig2.inputs().iter()) {
            if !self.structural_eq_tys_with_vis(arg_ty1, arg_ty2) {
                return false;
            }
        }

        let out_ty1 = sig1.output();
        let out_ty2 = sig2.output();
        self.structural_eq_tys_with_vis(out_ty1, out_ty2)
    }

    /// Compare two AST types for structural equivalence, ignoring names.
    ///
    /// If `match_vis` is `true`, the visibility of all `struct`/`enum`/`union`
    /// fields (i.e. if they are `pub`) must match between the two types.
    fn structural_eq_ast_tys(
        &self,
        ty1: &rustc_ast::Ty,
        ty2: &rustc_ast::Ty,
        match_vis: bool,
    ) -> bool {
        match (self.cx.opt_node_type(ty1.id), self.cx.opt_node_type(ty2.id)) {
            (Some(ty1), Some(ty2)) if match_vis => {
                return self.structural_eq_tys_with_vis(ty1, ty2)
            }
            (Some(ty1), Some(ty2)) => return self.structural_eq_tys(ty1, ty2),
            _ => {}
        }
        match (self.cx.try_resolve_ty(ty1), self.cx.try_resolve_ty(ty2)) {
            (Some(did1), Some(did2)) => self.structural_eq_defs(did1, did2, match_vis),
            _ => ty1.unnamed_equiv(ty2),
        }
    }

    /// Compare two Ty types for structural equivalence, ignoring names and visibility.
    pub fn structural_eq_tys(&self, ty1: Ty<'tcx>, ty2: Ty<'tcx>) -> bool {
        // We have to track which def ids we've seen so we don't recurse
        // infinitely
        let mut seen = HashSet::new();
        self.structural_eq_tys_impl(ty1, ty2, false, &mut seen)
    }

    /// Compare the type of a foreign declaration with the type of its
    /// definition, ignoring names and visibility.
    ///
    /// C allows an incomplete array declaration such as `extern int x[];` to
    /// refer to a complete definition such as `int x[3];`. We translate the
    /// incomplete array as `[T; 0]`, so it matches an array of any length with
    /// the same element type. This applies only to the declared type itself:
    /// zero-length fields are part of an ADT's layout, so nested array lengths
    /// must still match exactly.
    pub fn compatible_foreign_decl_tys(&self, decl_ty: Ty<'tcx>, def_ty: Ty<'tcx>) -> bool {
        if let (TyKind::Array(decl_elem, decl_len), TyKind::Array(def_elem, _)) =
            (decl_ty.kind(), def_ty.kind())
        {
            let tcx = self.cx.ty_ctxt();
            if try_eval_array_len(tcx, *decl_len) == Some(0) {
                return self.structural_eq_tys(*decl_elem, *def_elem);
            }
        }
        self.structural_eq_tys(decl_ty, def_ty)
    }

    /// Compare two Ty types for structural equivalence, ignoring names but matching visibility.
    fn structural_eq_tys_with_vis(&self, ty1: Ty<'tcx>, ty2: Ty<'tcx>) -> bool {
        // We have to track which def ids we've seen so we don't recurse
        // infinitely
        let mut seen = HashSet::new();
        self.structural_eq_tys_impl(ty1, ty2, true, &mut seen)
    }

    fn structural_eq_defs(&self, did1: DefId, did2: DefId, match_vis: bool) -> bool {
        // We have to track which def ids we've seen so we don't recurse
        // infinitely
        let mut seen = HashSet::new();
        self.structural_eq_defs_impl(did1, did2, match_vis, &mut seen)
    }

    fn structural_eq_tys_impl(
        &self,
        ty1: Ty<'tcx>,
        ty2: Ty<'tcx>,
        match_vis: bool,
        seen: &mut HashSet<(DefId, DefId)>,
    ) -> bool {
        // TODO: Make this follow the C rules for structural equivalence rather
        // than strict equivalence
        if ty1 == ty2 {
            return true;
        }

        let tcx = self.cx.ty_ctxt();

        match (&ty1.kind(), &ty2.kind()) {
            (TyKind::Adt(def1, substs1), TyKind::Adt(def2, substs2)) => {
                if def1.adt_kind() != def2.adt_kind() {
                    return false;
                }

                // Equal fields do not make packed, aligned, or differently
                // represented types interchangeable. The per-definition seed
                // only affects layout when randomization is enabled.
                let mut repr1 = def1.repr();
                let mut repr2 = def2.repr();
                if !repr1.can_randomize_type_layout() {
                    repr1.field_shuffle_seed = 0;
                }
                if !repr2.can_randomize_type_layout() {
                    repr2.field_shuffle_seed = 0;
                }
                if repr1 != repr2 {
                    return false;
                }

                if substs1.len() != substs2.len()
                    || !substs1.iter().zip(substs2.iter()).all(|(arg1, arg2)| {
                        match (arg1.unpack(), arg2.unpack()) {
                            (GenericArgKind::Type(ty1), GenericArgKind::Type(ty2)) => {
                                self.structural_eq_tys_impl(ty1, ty2, match_vis, seen)
                            }
                            (GenericArgKind::Lifetime(r1), GenericArgKind::Lifetime(r2)) => {
                                Self::structural_eq_regions(r1, r2)
                            }
                            (GenericArgKind::Const(c1), GenericArgKind::Const(c2)) => c1 == c2,
                            _ => false,
                        }
                    })
                {
                    trace!(
                        "Substituted types don't match between {:?} and {:?}",
                        ty1,
                        ty2
                    );
                    return false;
                }
                if let Some(mapping) = self.def_mapping {
                    if mapping.contains_key(&def1.did()) || mapping.contains_key(&def2.did()) {
                        // structural_eq_defs_impl will look up the defs in the
                        // mapping before calling us again.
                        return self.structural_eq_defs_impl(
                            def1.did(),
                            def2.did(),
                            match_vis,
                            seen,
                        );
                    }
                }

                if seen.contains(&(def1.did(), def2.did())) {
                    return true;
                }

                // Iterate separately over the variants and fields (as opposed to the `.all_fields()` flat map).
                // Otherwise, we may find a false equivalence for empty variants,
                // or, in general, the flattened iterator could have the same elements but different variant boundaries.
                def1.variants().len() == def2.variants().len()
                    && def1
                        .variants()
                        .iter()
                        .zip(def2.variants().iter())
                        .all(|(var1, var2)| {
                            var1.fields.len() == var2.fields.len()
                                && var1.fields.iter().zip(var2.fields.iter()).all(
                                    |(field1, field2)| {
                                        field1.ident(tcx).unnamed_equiv(&field2.ident(tcx))
                                            && (!match_vis || field1.vis == field2.vis)
                                            && self
                                                .equivalent_bitfield_attrs(field1.did, field2.did)
                                            && self.structural_eq_defs_impl(
                                                field1.did, field2.did, match_vis, seen,
                                            )
                                    },
                                )
                        })
            }

            (TyKind::Array(ty1, n1), TyKind::Array(ty2, n2)) => {
                let len1 = try_eval_array_len(tcx, *n1);
                let len2 = try_eval_array_len(tcx, *n2);
                // Zero-length fields are part of an ADT's layout, not a
                // wildcard. Incomplete extern arrays are handled separately
                // by `compatible_foreign_decl_tys`.
                if len1 != len2 || (len1.is_none() && n1 != n2) {
                    trace!("Array lengths don't match: {:?} and {:?}", n1, n2);
                    return false;
                }
                self.structural_eq_tys_impl(*ty1, *ty2, match_vis, seen)
            }

            (TyKind::Slice(ty1), TyKind::Slice(ty2)) => {
                self.structural_eq_tys_impl(*ty1, *ty2, match_vis, seen)
            }

            (TyKind::RawPtr(ty1, mutbl1), TyKind::RawPtr(ty2, mutbl2)) => {
                if mutbl1 != mutbl2 {
                    trace!("Mutability doesn't match: {:?} and {:?}", ty1, ty2);
                }
                mutbl1 == mutbl2 && self.structural_eq_tys_impl(*ty1, *ty2, match_vis, seen)
            }

            (TyKind::Ref(region1, ty1, mutbl1), TyKind::Ref(region2, ty2, mutbl2)) => {
                let regions_eq = Self::structural_eq_regions(*region1, *region2);
                if !regions_eq {
                    trace!("Regions don't match: {:?} and {:?}", ty1, ty2);
                }
                if mutbl1 != mutbl2 {
                    trace!("Mutability doesn't match: {:?} and {:?}", ty1, ty2);
                }
                regions_eq
                    && mutbl1 == mutbl2
                    && self.structural_eq_tys_impl(*ty1, *ty2, match_vis, seen)
            }

            (TyKind::FnDef(fn1, substs1), TyKind::FnDef(fn2, substs2)) => {
                if substs1.types().count() != substs2.types().count()
                    || !substs1
                        .types()
                        .zip(substs2.types())
                        .all(|(ty1, ty2)| self.structural_eq_tys_impl(ty1, ty2, match_vis, seen))
                {
                    trace!(
                        "Substituted types don't match between {:?} and {:?}",
                        ty1,
                        ty2
                    );
                    return false;
                }
                // warning: we're ignore lifetime and const generic params

                self.structural_eq_defs(*fn1, *fn2, match_vis)
            }

            (TyKind::FnPtr(sig1, hdr1), TyKind::FnPtr(sig2, hdr2)) => {
                let (fn1, fn2) = (sig1.with(*hdr1), sig2.with(*hdr2));
                // C callbacks taking VaList have higher-ranked lifetimes.
                // Compare their binders modulo names, preserving which uses
                // share a lifetime (including uses in generic arguments).
                let fn1 = tcx.anonymize_bound_vars(fn1);
                let fn2 = tcx.anonymize_bound_vars(fn2);
                if fn1.bound_vars() != fn2.bound_vars() {
                    return false;
                }
                let (fn1, fn2) = (fn1.skip_binder(), fn2.skip_binder());

                if fn1.inputs().len() != fn2.inputs().len()
                    || fn1.c_variadic != fn2.c_variadic
                    || fn1.abi != fn2.abi
                    || fn1.safety != fn2.safety
                {
                    trace!(
                        "Function pointers attributes don't match: {:?} and {:?}",
                        fn1,
                        fn2
                    );
                    return false;
                }

                if !self.structural_eq_tys_impl(fn1.output(), fn2.output(), match_vis, seen) {
                    trace!(
                        "Function pointer output types don't match: {:?} and {:?}",
                        fn1,
                        fn2
                    );
                    return false;
                }

                fn1.inputs()
                    .iter()
                    .zip(fn2.inputs().iter())
                    .all(|(ty1, ty2)| self.structural_eq_tys_impl(*ty1, *ty2, match_vis, seen))
            }

            (TyKind::Tuple(_), TyKind::Tuple(_)) => {
                ty1.tuple_fields().len() == ty2.tuple_fields().len()
                    && ty1
                        .tuple_fields()
                        .iter()
                        .zip(ty2.tuple_fields().iter())
                        .all(|(ty1, ty2)| self.structural_eq_tys_impl(ty1, ty2, match_vis, seen))
            }

            (TyKind::Foreign(did1), TyKind::Foreign(did2)) => {
                // Foreign types are matched by symbol name
                let matching = tcx.item_name(*did1) == tcx.item_name(*did2);
                if !matching {
                    trace!("Foreign types did not match: {:?} and {:?}", ty1, ty2);
                }
                matching
            }

            // Allow foreign opaque types to match against any ADT with the same
            // name
            (TyKind::Foreign(foreign_did), TyKind::Adt(adt, _substs))
            | (TyKind::Adt(adt, _substs), TyKind::Foreign(foreign_did)) => {
                let matching = tcx.item_name(*foreign_did) == tcx.item_name(adt.did());
                if !matching {
                    trace!("Foreign type did not match ADT: {:?} and {:?}", ty1, ty2);
                }
                matching
            }

            // We don't handle anything else here, and hopefully won't need
            // to...
            _ => {
                trace!("Unhandled types {:?} and {:?}", ty1.kind(), ty2.kind());
                false
            }
        }
    }

    /// Early-bound lifetimes belong to the definitions being compared, such as
    /// the `'a` the transpiler adds to structs containing a `va_list`, so
    /// compare them by position rather than by their defining item.
    fn structural_eq_regions(r1: Region<'tcx>, r2: Region<'tcx>) -> bool {
        match (r1.kind(), r2.kind()) {
            (ty::ReEarlyParam(e1), ty::ReEarlyParam(e2)) => e1.index == e2.index,
            _ => r1 == r2,
        }
    }

    /// Bitfield accessors are generated from attributes, so equal backing
    /// arrays alone do not establish equivalent field names, types, or offsets.
    fn equivalent_bitfield_attrs(&self, did1: DefId, did2: DefId) -> bool {
        let tcx = self.cx.ty_ctxt();
        let bitfield = Symbol::intern("bitfield");
        let ty_key = Symbol::intern("ty");
        let mut right = tcx.get_attrs(did2, bitfield);
        for left in tcx.get_attrs(did1, bitfield) {
            let Some(right) = right.next() else {
                return false;
            };
            // Unlike `ast::Attribute::meta_item_list`, the HIR method accepts any delimiter,
            // so take the lists from the rebuilt `MetaItem`s instead.
            let (meta1, meta2) = (hir_attr_meta(left), hir_attr_meta(right));
            let lists = (
                meta1.as_ref().and_then(|meta| meta.meta_item_list()),
                meta2.as_ref().and_then(|meta| meta.meta_item_list()),
            );
            let (Some(args1), Some(args2)) = lists else {
                if !meta1.ast_equiv(&meta2) {
                    return false;
                }
                continue;
            };
            if args1.len() != args2.len() {
                return false;
            }
            for (a, b) in args1.iter().zip(args2) {
                let equivalent = if a.has_name(ty_key) && b.has_name(ty_key) {
                    // Each crate's derive resolved its own `ty` string.
                    let get1 = self.bitfield_getter_ty(did1, args1);
                    get1.is_some() && get1 == self.bitfield_getter_ty(did2, args2)
                } else {
                    a.ast_equiv(b)
                };
                if !equivalent {
                    return false;
                }
            }
        }
        right.next().is_none()
    }

    /// The output type of the getter that the `BitfieldStruct` derive emits for
    /// this bitfield, as resolved by the owning crate.
    fn bitfield_getter_ty(&self, field: DefId, args: &[MetaItemInner]) -> Option<Ty<'tcx>> {
        let tcx = self.cx.ty_ctxt();
        let name = args
            .iter()
            .find(|arg| arg.has_name(Symbol::intern("name")))?
            .value_str()?;
        let name = name.as_str();
        let name = Symbol::intern(name.strip_prefix("r#").unwrap_or(name));
        let adt = tcx.parent(field);
        if tcx.def_kind(adt) != DefKind::Struct {
            return None;
        }
        tcx.inherent_impls(adt)
            .iter()
            .filter(|&&imp| tcx.is_automatically_derived(imp))
            .find_map(|&imp| {
                let getter = tcx
                    .associated_items(imp)
                    .filter_by_name_unhygienic(name)
                    .find(|item| item.kind == ty::AssocKind::Fn)?;
                Some(
                    tcx.fn_sig(getter.def_id)
                        .instantiate_identity()
                        .skip_binder()
                        .output(),
                )
            })
    }

    fn structural_eq_defs_impl(
        &self,
        did1: DefId,
        did2: DefId,
        match_vis: bool,
        seen: &mut HashSet<(DefId, DefId)>,
    ) -> bool {
        let did1 = *self
            .def_mapping
            .and_then(|mapping| mapping.get(&did1))
            .unwrap_or(&did1);
        let did2 = *self
            .def_mapping
            .and_then(|mapping| mapping.get(&did2))
            .unwrap_or(&did2);

        // Convert to TyCtxt types and compare
        if seen.contains(&(did1, did2)) {
            return true;
        }
        seen.insert((did1, did2));
        self.structural_eq_tys_impl(
            self.cx.def_type(did1),
            self.cx.def_type(did2),
            match_vis,
            seen,
        )
    }

    pub fn eq_tys(&self, ty1: Ty<'tcx>, ty2: Ty<'tcx>) -> bool {
        // TODO: Make this follow the C rules for structural equivalence rather
        // than strict equivalence
        if ty1 == ty2 {
            return true;
        }

        let tcx = self.cx.ty_ctxt();

        match (&ty1.kind(), &ty2.kind()) {
            (TyKind::Adt(def1, substs1), TyKind::Adt(def2, substs2)) => {
                if substs1.types().count() != substs2.types().count()
                    || !substs1
                        .types()
                        .zip(substs2.types())
                        .all(|(ty1, ty2)| self.eq_tys(ty1, ty2))
                {
                    trace!(
                        "Substituted types don't match between {:?} and {:?}",
                        ty1,
                        ty2
                    );
                    return false;
                }
                // warning: we're ignore lifetime and const generic params

                if let Some(mapping) = self.def_mapping {
                    let did1 = mapping.get(&def1.did());
                    let did2 = mapping.get(&def2.did());
                    if did1.is_some() || did2.is_some() {
                        // We need to look up the type of the replacement def
                        // and compare using that.
                        let did1 = *mapping.get(&def1.did()).unwrap_or(&def1.did());
                        let did2 = *mapping.get(&def2.did()).unwrap_or(&def2.did());
                        return self.eq_tys(self.cx.def_type(did1), self.cx.def_type(did2));
                    }
                }

                def1.all_fields().count() == def2.all_fields().count()
                    && def1
                        .all_fields()
                        .zip(def2.all_fields())
                        .all(|(field1, field2)| {
                            let def1 = self
                                .def_mapping
                                .and_then(|m| m.get(&field1.did))
                                .unwrap_or(&field1.did);
                            let def2 = self
                                .def_mapping
                                .and_then(|m| m.get(&field2.did))
                                .unwrap_or(&field2.did);
                            field1.ident(tcx).unnamed_equiv(&field2.ident(tcx)) && def1 == def2
                        })
            }

            (TyKind::Array(ty1, n1), TyKind::Array(ty2, n2)) => {
                let len1 = try_eval_array_len(tcx, *n1);
                let len2 = try_eval_array_len(tcx, *n2);
                // We allow 0 length arrays to match any length arrays. This
                // isn't exactly the C definition of compatible extern global
                // array types with global array definitions, but it should be
                // apply in practice as we translate empty extern array lengths
                // into 0 length extern arrays.
                if len1 != len2 && len1 != Some(0) && len2 != Some(0) {
                    trace!("Array lengths don't match: {:?} and {:?}", n1, n2);
                    return false;
                }
                self.eq_tys(*ty1, *ty2)
            }

            (TyKind::Slice(ty1), TyKind::Slice(ty2)) => self.eq_tys(*ty1, *ty2),

            (TyKind::RawPtr(ty1, mutbl1), TyKind::RawPtr(ty2, mutbl2)) => {
                if mutbl1 != mutbl2 {
                    trace!("Mutability doesn't match: {:?} and {:?}", ty1, ty2);
                }
                mutbl1 == mutbl2 && self.eq_tys(*ty1, *ty2)
            }

            (TyKind::Ref(region1, ty1, mutbl1), TyKind::Ref(region2, ty2, mutbl2)) => {
                if region1 != region2 {
                    trace!("Regions don't match: {:?} and {:?}", ty1, ty2);
                }
                if mutbl1 != mutbl2 {
                    trace!("Mutability doesn't match: {:?} and {:?}", ty1, ty2);
                }
                region1 == region2 && mutbl1 == mutbl2 && self.eq_tys(*ty1, *ty2)
            }

            (TyKind::FnDef(fn1, substs1), TyKind::FnDef(fn2, substs2)) => {
                if substs1.types().count() != substs2.types().count()
                    || !substs1
                        .types()
                        .zip(substs2.types())
                        .all(|(ty1, ty2)| self.eq_tys(ty1, ty2))
                {
                    trace!(
                        "Substituted types don't match between {:?} and {:?}",
                        ty1,
                        ty2
                    );
                    return false;
                }
                // warning: we're ignore lifetime and const generic params

                let def1 = self.def_mapping.and_then(|m| m.get(fn1)).unwrap_or(fn1);
                let def2 = self.def_mapping.and_then(|m| m.get(fn2)).unwrap_or(fn2);
                def1 == def2
            }

            (TyKind::FnPtr(sig1, hdr1), TyKind::FnPtr(sig2, hdr2)) => {
                let (fn1, fn2) = (sig1.with(*hdr1), sig2.with(*hdr2));
                let (fn1, fn2) = match (fn1.no_bound_vars(), fn2.no_bound_vars()) {
                    (Some(x), Some(y)) => (x, y),
                    _ => {
                        trace!("Function pointers have bound vars: {:?} and {:?}", fn1, fn2);
                        return false;
                    }
                };

                if fn1.inputs().len() != fn2.inputs().len()
                    || fn1.c_variadic != fn2.c_variadic
                    || fn1.abi != fn2.abi
                {
                    trace!(
                        "Function pointers attributes don't match: {:?} and {:?}",
                        fn1,
                        fn2
                    );
                    return false;
                }

                if !self.eq_tys(fn1.output(), fn2.output()) {
                    trace!(
                        "Function pointer output types don't match: {:?} and {:?}",
                        fn1,
                        fn2
                    );
                    return false;
                }

                fn1.inputs()
                    .iter()
                    .zip(fn2.inputs().iter())
                    .all(|(ty1, ty2)| self.eq_tys(*ty1, *ty2))
            }

            (TyKind::Tuple(_), TyKind::Tuple(_)) => {
                ty1.tuple_fields().len() == ty2.tuple_fields().len()
                    && ty1
                        .tuple_fields()
                        .iter()
                        .zip(ty2.tuple_fields().iter())
                        .all(|(ty1, ty2)| self.eq_tys(ty1, ty2))
            }

            (TyKind::Foreign(did1), TyKind::Foreign(did2)) => {
                // Foreign types are matched by symbol name
                let matching = tcx.item_name(*did1) == tcx.item_name(*did2);
                if !matching {
                    trace!("Foreign types did not match: {:?} and {:?}", ty1, ty2);
                }
                matching
            }

            // Allow foreign opaque types to match against any ADT with the same
            // name
            (TyKind::Foreign(foreign_did), TyKind::Adt(adt, _substs))
            | (TyKind::Adt(adt, _substs), TyKind::Foreign(foreign_did)) => {
                let matching = tcx.item_name(*foreign_did) == tcx.item_name(adt.did());
                if !matching {
                    trace!("Foreign type did not match ADT: {:?} and {:?}", ty1, ty2);
                }
                matching
            }

            // We don't handle anything else here, and hopefully won't need
            // to...
            _ => {
                trace!("Unhandled types {:?} and {:?}", ty1.kind(), ty2.kind());
                false
            }
        }
    }

    #[allow(unused)]
    pub fn eq_fn_sigs(&self, sig1: FnSig<'tcx>, sig2: FnSig<'tcx>) -> bool {
        if sig1.inputs().len() != sig2.inputs().len() {
            return false;
        }

        if sig1.c_variadic != sig2.c_variadic {
            return false;
        }

        for (&arg_ty1, &arg_ty2) in sig1.inputs().iter().zip(sig2.inputs().iter()) {
            if !self.eq_tys(arg_ty1, arg_ty2) {
                return false;
            }
        }

        let out_ty1 = sig1.output();
        let out_ty2 = sig2.output();
        self.eq_tys(out_ty1, out_ty2)
    }
}

/// HIR attributes have no `meta()`: rebuild the `MetaItem` that
/// `ast::Attribute::meta` produces from the same path and arguments.
fn hir_attr_meta(attr: &hir::Attribute) -> Option<rustc_ast::MetaItem> {
    let hir::AttrKind::Normal(item) = &attr.kind else {
        return None;
    };
    let kind = match &item.args {
        hir::AttrArgs::Empty => rustc_ast::MetaItemKind::Word,
        hir::AttrArgs::Delimited(args)
            if args.delim == rustc_ast::token::Delimiter::Parenthesis =>
        {
            rustc_ast::MetaItemKind::List(rustc_ast::MetaItemKind::list_from_tokens(
                args.tokens.clone(),
            )?)
        }
        hir::AttrArgs::Delimited(_) => return None,
        hir::AttrArgs::Eq { expr, .. } => rustc_ast::MetaItemKind::NameValue(expr.clone()),
    };
    Some(rustc_ast::MetaItem {
        unsafety: rustc_ast::Safety::Default,
        path: Path {
            span: item.path.span,
            segments: item
                .path
                .segments
                .iter()
                .map(|&ident| rustc_ast::PathSegment::from_ident(ident))
                .collect(),
            tokens: None,
        },
        kind,
        span: attr.span,
    })
}

/// Evaluate an array length without changing opacity or turning unevaluated
/// generic constants into a panic.
pub(crate) fn try_eval_array_len<'tcx>(
    tcx: TyCtxt<'tcx>,
    value: rustc_middle::ty::Const<'tcx>,
) -> Option<u64> {
    tcx.try_normalize_erasing_regions(empty_typing_env(), value)
        .ok()
        .and_then(|value| value.try_to_target_usize(tcx))
}
