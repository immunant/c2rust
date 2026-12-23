use log::debug;
use rustc_ast::ptr::P;
use rustc_ast::token::Lit;
use rustc_ast::{Crate, Expr, ExprKind, LitKind, Stmt, StmtKind, UnOp};
use rustc_hir::def::{DefKind, Res};
use rustc_hir::{self as hir, HirId};
use rustc_hir_typeck::expr_use_visitor::*;
use rustc_middle::hir::place::PlaceWithHirId;
use rustc_middle::mir::FakeReadCause;
use rustc_middle::ty::{self, TyCtxt};
use std::cell::Cell;
use std::rc::Rc;

use crate::ast_builder::mk;
use crate::command::{CommandState, Registry};
use crate::driver::Phase;
use crate::match_or;
use crate::matcher::{find_first, mut_visit_match_with, replace_expr, MatchCtxt, Subst};
use crate::transform::Transform;
use crate::RefactorCtxt;

/// # `reconstruct_while` Command
///
/// Obsolete - the translator now does this automatically.
///
/// Usage: `reconstruct_while`
///
/// Replaces all instances of `loop { if !cond { break; } ... }` with `while` loops.
pub struct ReconstructWhile;

impl Transform for ReconstructWhile {
    fn transform(&self, krate: &mut Crate, st: &CommandState, cx: &RefactorCtxt) {
        replace_expr(
            st,
            cx,
            krate,
            r#"
                $'label:?Ident: loop {
                    if !($cond:Expr) {
                        break;
                    }
                    $body:MultiStmt;
                }
            "#,
            r#"
                $'label: while $cond {
                    $body:MultiStmt;
                }
            "#,
        )
    }
}

/// # `reconstruct_for_range` Command
///
/// Usage: `reconstruct_for_range`
///
/// Replaces `i = start; while i < end { ...; i += step; }` with
/// `for i in (start .. end).step_by(step) { ...; }`.
///
/// This takes a pretty conservative approach: the command only replaces the loop
/// if the induction variable is an integer that is written exactly once inside the
/// loop (by the increment statement) and never read outside the loop, if no
/// `continue` skips the increment, and if `end` and `step` only use literals,
/// constants, and local variables that the loop can't modify.
pub struct ReconstructForRange;

impl Transform for ReconstructForRange {
    fn transform(&self, krate: &mut Crate, st: &CommandState, cx: &RefactorCtxt) {
        let mut mcx = MatchCtxt::new(st, cx);
        let pat_str = r#"
            $i:Expr = $start:Expr;
            $'label:?Ident: while $cond:Expr {
                $body:MultiStmt;
                $incr:Stmt;
            }"#;
        let pat = mcx.parse_stmts(pat_str);

        let lt_cond = mcx.parse_expr("$i < $end:Expr");
        let le_cond = mcx.parse_expr("$i <= $end:Expr");

        let i_plus_eq = mcx.parse_expr("$i += $step:Expr");
        let i_eq_plus = mcx.parse_expr("$i = $i + $step:Expr");

        let range_one_excl = mcx.parse_stmts("$'label: for $ipat:Pat in $start .. $end { $body; }");
        let range_one_incl =
            mcx.parse_stmts("$'label: for $ipat:Pat in $start ..= $end { $body; }");
        let range_step_excl = mcx.parse_stmts(
            "$'label: for $ipat:Pat in ($start .. $end).step_by($step as usize) { $body; }",
        );
        let range_step_incl = mcx.parse_stmts(
            "$'label: for $ipat:Pat in ($start ..= $end).step_by($step as usize) { $body; }",
        );

        mut_visit_match_with(mcx, pat, krate, |orig, mut mcx| {
            let cond = mcx.bindings.get::<_, P<Expr>>("$cond").unwrap().clone();
            let range_excl = if mcx.try_match(&*lt_cond, &cond).is_ok() {
                true
            } else if mcx.try_match(&*le_cond, &cond).is_ok() {
                false
            } else {
                return;
            };

            let incr = match mcx.bindings.get::<_, Stmt>("$incr").unwrap().kind {
                StmtKind::Semi(ref e) | StmtKind::Expr(ref e) => e.clone(),
                _ => {
                    return;
                }
            };
            if mcx.try_match(&*i_plus_eq, &incr).is_err()
                && mcx.try_match(&*i_eq_plus, &incr).is_err()
            {
                return;
            }

            // The range is only evaluated once, unlike the condition and the increment.
            let mut range_vars = Vec::new();
            for name in ["$end", "$step"] {
                let e = mcx.bindings.get::<_, P<Expr>>(name).unwrap();
                if !collect_range_vars(cx, e, &mut range_vars) {
                    return;
                }
            }

            let tcx = cx.ty_ctxt();
            let hir_map = cx.hir_map();
            // A loop that ends its block is the block's tail expression in the HIR,
            // so there is no HIR statement to look up.
            let while_expr = match_or!([orig[1].kind]
                                       StmtKind::Semi(ref e) | StmtKind::Expr(ref e) => e; return);
            let while_hir_id = match_or!([hir_map.opt_node_to_hir_id(while_expr.id)]
                                         Some(x) => x; return);
            let parent_did = tcx.hir().enclosing_body_owner(while_hir_id);
            // Inside a closure, `ExprUseVisitor` treats captured variables differently
            // and doesn't report the ones that nested closures capture.
            if tcx.is_closure_like(parent_did.to_def_id()) {
                return;
            }
            let var_expr = mcx.bindings.get::<_, P<Expr>>("$i").unwrap().clone();
            let var_hir_id = match_or!([cx.try_resolve_expr_hir(&var_expr)]
                                       Some(Res::Local(x)) => x; return);
            // Ranges of floats can't be iterated over.
            if !tcx.typeck(parent_did).node_type(var_hir_id).is_integral() {
                return;
            }
            let writes_inside_loop = Rc::new(Cell::new(0));
            let reads_outside_loop = Rc::new(Cell::new(0));
            let must_keep_loop = Rc::new(Cell::new(false));
            let delegate = ForRangeDelegate {
                tcx,
                while_hir_id,
                parent_hir_id: hir_map.local_def_id_to_hir_id(parent_did),
                var_hir_id,
                range_vars,

                writes_inside_loop: writes_inside_loop.clone(),
                reads_outside_loop: reads_outside_loop.clone(),
                must_keep_loop: must_keep_loop.clone(),
            };

            let parent_body_id = hir_map.body_owned_by(parent_did);
            // ExprUseVisitor's public post-typecheck entry point needs the compiler's
            // LateContext. Let rustc construct it, including the body's parameter
            // environment and cached typeck results. This pass has no lints; the
            // refactor driver also registers no external late module passes.
            rustc_lint::late_lint_mod(
                tcx,
                tcx.parent_module_from_def_id(parent_did),
                ForRangeUsePass {
                    body_id: parent_body_id,
                    delegate,
                },
            );
            assert!(writes_inside_loop.get() > 0);
            debug!(
                "Loop variable '{:?}' writes:{} reads:{} must_keep_loop:{}",
                var_expr,
                writes_inside_loop.get(),
                reads_outside_loop.get(),
                must_keep_loop.get()
            );
            if writes_inside_loop.get() > 1 || reads_outside_loop.get() > 0 || must_keep_loop.get()
            {
                return;
            }

            if let ExprKind::Path(ref qself, ref path) = var_expr.kind {
                let var_pat = if qself.is_none()
                    && path.segments.len() == 1
                    && path.segments[0].args.is_none()
                {
                    // If this path is a single-segment identifier,
                    // we need to emit it as a `PatKind::Ident`
                    mk().span(var_expr.span).ident_pat(path.segments[0].ident)
                } else {
                    mk().span(var_expr.span)
                        .qpath_pat(qself.clone(), path.clone())
                };
                mcx.bindings.add("$ipat", var_pat);
            } else {
                return;
            };

            let step = mcx.bindings.get::<_, P<Expr>>("$step").unwrap();
            let repl_step = match (is_one_expr(step), range_excl) {
                (true, true) => range_one_excl.clone(),
                (true, false) => range_one_incl.clone(),
                (false, true) => range_step_excl.clone(),
                (false, false) => range_step_incl.clone(),
            };
            *orig = repl_step.subst(st, cx, &mcx.bindings);
        });
    }

    fn min_phase(&self) -> Phase {
        Phase::Phase3
    }
}

fn is_one_expr(e: &Expr) -> bool {
    match e.kind {
        ExprKind::Lit(ref l) => is_one_lit(l),
        _ => false,
    }
}

fn is_one_lit(l: &Lit) -> bool {
    matches!(LitKind::from_token_lit(*l), Ok(LitKind::Int(value, _)) if value.get() == 1)
}

/// Adds the local variables that `e` reads to `vars`. Returns `false` if the value of `e`
/// may change even when they don't, for example because it reads through a pointer.
fn collect_range_vars(cx: &RefactorCtxt, e: &Expr, vars: &mut Vec<HirId>) -> bool {
    match e.kind {
        ExprKind::Lit(_) => true,
        ExprKind::Paren(ref e)
        | ExprKind::Cast(ref e, _)
        | ExprKind::Unary(UnOp::Neg | UnOp::Not, ref e) => collect_range_vars(cx, e, vars),
        ExprKind::Binary(_, ref lhs, ref rhs) => {
            collect_range_vars(cx, lhs, vars) && collect_range_vars(cx, rhs, vars)
        }
        ExprKind::Path(..) => match cx.try_resolve_expr_hir(e) {
            Some(Res::Local(x)) => {
                vars.push(x);
                true
            }
            Some(Res::Def(DefKind::Const | DefKind::AssocConst | DefKind::ConstParam, _)) => true,
            _ => false,
        },
        _ => false,
    }
}

struct ForRangeUsePass<'tcx> {
    body_id: rustc_hir::BodyId,
    delegate: ForRangeDelegate<'tcx>,
}

impl rustc_session::lint::LintPass for ForRangeUsePass<'_> {
    fn name(&self) -> &'static str {
        "C2RustForRangeUses"
    }
    fn get_lints(&self) -> rustc_session::lint::LintVec {
        Vec::new()
    }
}

impl<'tcx> rustc_lint::LateLintPass<'tcx> for ForRangeUsePass<'tcx> {
    fn check_body(&mut self, cx: &rustc_lint::LateContext<'tcx>, body: &rustc_hir::Body<'tcx>) {
        if body.id() == self.body_id {
            let owner = cx.tcx.hir().body_owner_def_id(body.id());
            let Ok(()) =
                ExprUseVisitor::for_clippy(cx, owner, &mut self.delegate).consume_body(body);
        }
    }

    fn check_expr(&mut self, _cx: &rustc_lint::LateContext<'tcx>, e: &hir::Expr<'tcx>) {
        // `continue` skips the increment in a `while` loop, but not in a `for` loop.
        if let hir::ExprKind::Continue(dest) = e.kind {
            if dest.target_id == Ok(self.delegate.while_hir_id) {
                self.delegate.must_keep_loop.set(true);
            }
        }
    }
}

struct ForRangeDelegate<'tcx> {
    tcx: TyCtxt<'tcx>,
    while_hir_id: HirId,
    parent_hir_id: HirId,
    var_hir_id: HirId,
    /// The variables that the end and the step of the range depend on.
    range_vars: Vec<HirId>,

    writes_inside_loop: Rc<Cell<usize>>,
    reads_outside_loop: Rc<Cell<usize>>,
    must_keep_loop: Rc<Cell<bool>>,
}

impl ForRangeDelegate<'_> {
    fn node_inside_loop(&self, id: HirId) -> bool {
        let mut cur_id = id;
        loop {
            if cur_id == self.while_hir_id {
                return true;
            }
            if cur_id == self.parent_hir_id {
                return false;
            }

            let parent_id = self.tcx.parent_hir_id(cur_id);
            if parent_id == cur_id {
                panic!(
                    "expected node {} inside parent item {}",
                    id, self.parent_hir_id
                );
            }
            cur_id = parent_id;
        }
    }
}

impl<'tcx> Delegate<'tcx> for ForRangeDelegate<'tcx> {
    fn consume(&mut self, cmt: &PlaceWithHirId<'tcx>, _diag_expr_id: HirId) {
        match cmt.place.base {
            PlaceBase::Local(hir_id) if hir_id == self.var_hir_id => {}
            _ => return,
        }

        if !self.node_inside_loop(cmt.hir_id) {
            self.reads_outside_loop
                .set(self.reads_outside_loop.get() + 1);
        }
    }

    fn borrow(&mut self, cmt: &PlaceWithHirId<'tcx>, _diag_expr_id: HirId, bk: ty::BorrowKind) {
        let hir_id = match_or!([cmt.place.base] PlaceBase::Local(x) => x; return);
        if bk == ty::BorrowKind::Mutable && self.range_vars.contains(&hir_id) {
            // The loop may write through a pointer that was created outside of it
            self.must_keep_loop.set(true);
        }
        if hir_id != self.var_hir_id {
            return;
        }

        if bk == ty::BorrowKind::Mutable {
            if !self.node_inside_loop(cmt.hir_id) {
                // Be conservative here and assume that a
                // mutable borrow outside the loop implies a read
                self.reads_outside_loop
                    .set(self.reads_outside_loop.get() + 1);
            } else {
                self.writes_inside_loop
                    .set(self.writes_inside_loop.get() + 1);
            }
        } else if !self.node_inside_loop(cmt.hir_id) {
            self.reads_outside_loop
                .set(self.reads_outside_loop.get() + 1);
        }
    }

    fn mutate(&mut self, cmt: &PlaceWithHirId<'tcx>, _diag_expr_id: HirId) {
        let hir_id = match_or!([cmt.place.base] PlaceBase::Local(x) => x; return);
        if !self.node_inside_loop(cmt.hir_id) {
            return;
        }

        if self.range_vars.contains(&hir_id) {
            self.must_keep_loop.set(true);
        }
        if hir_id == self.var_hir_id {
            self.writes_inside_loop
                .set(self.writes_inside_loop.get() + 1);
        }
    }

    fn fake_read(
        &mut self,
        _cmt: &PlaceWithHirId<'tcx>,
        _cause: FakeReadCause,
        _diag_expr_id: HirId,
    ) {
    }
}

/// # `remove_unused_labels` Command
///
/// Usage: `remove_unused_labels`
///
/// Removes loop labels that are not used in a named `break` or `continue`.
pub struct RemoveUnusedLabels;

fn remove_unused_labels_from_loop_kind(
    krate: &mut Crate,
    st: &CommandState,
    cx: &RefactorCtxt,
    pat: &str,
    repl: &str,
) {
    let mut mcx = MatchCtxt::new(st, cx);
    let pat = mcx.parse_expr(pat);
    let repl = mcx.parse_expr(repl);

    let find_continue = mcx.parse_expr("continue $'label");
    let find_break = mcx.parse_expr("break $'label");
    let find_break_expr = mcx.parse_expr("break $'label $bv:Expr");

    mut_visit_match_with(mcx, pat, krate, |orig, mcx| {
        let body = mcx.bindings.get::<_, Vec<Stmt>>("$body").unwrap();
        // TODO: Would be nice to get rid of the clones of body.  Might require making
        // `find_first` use a visitor instead of a `fold`, which means duplicating a lot of the
        // `PatternFolder` definitions in matcher.rs to make `PatternVisitor` variants.
        if find_first(
            st,
            cx,
            find_continue.clone().subst(st, cx, &mcx.bindings),
            &mut body.clone(),
        )
        .is_none()
            && find_first(
                st,
                cx,
                find_break.clone().subst(st, cx, &mcx.bindings),
                &mut body.clone(),
            )
            .is_none()
            && find_first(
                st,
                cx,
                find_break_expr.clone().subst(st, cx, &mcx.bindings),
                &mut body.clone(),
            )
            .is_none()
        {
            *orig = repl.clone().subst(st, cx, &mcx.bindings);
        }
    });
}

impl Transform for RemoveUnusedLabels {
    fn transform(&self, krate: &mut Crate, st: &CommandState, cx: &RefactorCtxt) {
        remove_unused_labels_from_loop_kind(
            krate,
            st,
            cx,
            "$'label:Ident: loop { $body:MultiStmt; }",
            "loop { $body; }",
        );
        remove_unused_labels_from_loop_kind(
            krate,
            st,
            cx,
            "$'label:Ident: while $cond:Expr { $body:MultiStmt; }",
            "while $cond { $body; }",
        );
        remove_unused_labels_from_loop_kind(
            krate,
            st,
            cx,
            "$'label:Ident: while let $pat:Pat = $init:Expr { $body:MultiStmt; }",
            "while let $pat = $init { $body; }",
        );
        remove_unused_labels_from_loop_kind(
            krate,
            st,
            cx,
            "$'label:Ident: for $pat:Pat in $iter { $body:MultiStmt; }",
            "for $pat in $iter { $body; }",
        );
    }
}

pub fn register_commands(reg: &mut Registry) {
    use super::mk;

    reg.register("reconstruct_while", |_args| mk(ReconstructWhile));
    reg.register("reconstruct_for_range", |_args| mk(ReconstructForRange));
    reg.register("remove_unused_labels", |_args| mk(RemoveUnusedLabels));
}
