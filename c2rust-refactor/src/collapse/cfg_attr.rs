use crate::ast_manip::mut_visit::{self, MutVisitor};
use log::info;
use rustc_ast::ptr::P;
use rustc_ast::visit::{self, AssocCtxt, Visitor};
use rustc_ast::*;
use rustc_span::sym;
use smallvec::SmallVec;
use std::collections::HashMap;

use crate::ast_manip::{GetNodeId, MutVisit, Visit};

struct CollectCfgAttrs {
    node_attrs: HashMap<NodeId, Vec<Attribute>>,
}

impl CollectCfgAttrs {
    fn collect<T: HasAttrs + GetNodeId>(&mut self, x: &T) {
        let attrs = x.attrs();
        if attrs.iter().any(|attr| attr.has_name(sym::cfg_attr)) {
            self.node_attrs.insert(x.get_node_id(), attrs.to_vec());
        }
    }
}

macro_rules! collect_cfg_attrs {
    ($($visit_thing:ident($Thing:ty), $walk_thing:ident;)*) => {
        impl<'ast> Visitor<'ast> for CollectCfgAttrs {
            $(
                fn $visit_thing(&mut self, x: &'ast $Thing) {
                    self.collect(x);
                    visit::$walk_thing(self, x);
                }
            )*

            fn visit_assoc_item(&mut self, i: &'ast AssocItem, ctxt: AssocCtxt) {
                self.collect(i);
                visit::walk_assoc_item(self, i, ctxt);
            }

            fn visit_mac_call(&mut self, mac: &'ast MacCall) {
                visit::walk_mac(self, mac)
            }
        }
    };
}

collect_cfg_attrs! {
    visit_item(Item), walk_item;
    visit_foreign_item(ForeignItem), walk_item;
    visit_stmt(Stmt), walk_stmt;
    visit_expr(Expr), walk_expr;
    // TODO: extend this list with the remaining node types
}

pub fn collect_cfg_attrs(krate: &Crate) -> HashMap<NodeId, Vec<Attribute>> {
    let mut v = CollectCfgAttrs {
        node_attrs: HashMap::new(),
    };
    v.collect(krate);
    krate.visit(&mut v);
    v.node_attrs
}

struct RestoreCfgAttrs {
    node_attrs: HashMap<NodeId, Vec<Attribute>>,
}

impl RestoreCfgAttrs {
    fn restore<T: HasAttrs + GetNodeId>(&mut self, x: &mut T) {
        if let Some(original) = self.node_attrs.get(&x.get_node_id()) {
            let cfg_attrs: Vec<_> = original
                .iter()
                .filter(|a| a.has_name(sym::cfg_attr))
                .collect();
            info!(
                "RESTORE ATTRS {:?} onto {:?}",
                cfg_attrs
                    .iter()
                    .copied()
                    .map(rustc_ast_pretty::pprust::attribute_to_string)
                    .collect::<Vec<_>>(),
                x.attrs()
                    .iter()
                    .map(rustc_ast_pretty::pprust::attribute_to_string)
                    .collect::<Vec<_>>()
            );
            x.visit_attrs(|attrs| {
                // Drop attrs that were produced by evaluation of one of the `#[cfg_attr]`s.
                attrs.retain(|a| !cfg_attrs.iter().any(|ca| ca.span.contains(a.span)));
                // Restore conditionals before their original neighbors. Attribute order
                // matters, e.g. when two lint levels apply to the same code.
                let mut before = attrs.len();
                for attr in original.iter().rev() {
                    if attr.has_name(sym::cfg_attr) {
                        attrs.insert(before, attr.clone());
                    } else if let Some(index) = attrs.iter().position(|a| a.id == attr.id) {
                        before = index;
                    }
                }
            });
            info!(
                "  attrs changed to {:?}",
                x.attrs()
                    .iter()
                    .map(rustc_ast_pretty::pprust::attribute_to_string)
                    .collect::<Vec<_>>()
            );
        }
    }
}

impl MutVisitor for RestoreCfgAttrs {
    fn flat_map_item(&mut self, mut i: P<Item>) -> SmallVec<[P<Item>; 1]> {
        self.restore(&mut i);
        mut_visit::walk_flat_map_item(self, i)
    }

    fn flat_map_assoc_item(
        &mut self,
        item: P<AssocItem>,
        ctxt: rustc_ast::visit::AssocCtxt,
    ) -> SmallVec<[P<AssocItem>; 1]> {
        let mut i = item;
        self.restore(&mut i);
        mut_visit::walk_flat_map_assoc_item(self, i, ctxt)
    }

    fn flat_map_foreign_item(&mut self, mut i: P<ForeignItem>) -> SmallVec<[P<ForeignItem>; 1]> {
        self.restore(&mut i);
        mut_visit::walk_flat_map_foreign_item(self, i)
    }

    fn flat_map_stmt(&mut self, mut s: Stmt) -> SmallVec<[Stmt; 1]> {
        self.restore(&mut s);
        mut_visit::walk_flat_map_stmt(self, s)
    }

    fn visit_expr(&mut self, e: &mut P<Expr>) {
        self.restore(e);
        mut_visit::walk_expr(self, e)
    }

    fn visit_mac_call(&mut self, mac: &mut MacCall) {
        mut_visit::walk_mac(self, mac)
    }

    // TODO: extend this impl with the remaining node types
}

pub fn restore_cfg_attrs(krate: &mut Crate, node_attrs: HashMap<NodeId, Vec<Attribute>>) {
    let mut f = RestoreCfgAttrs { node_attrs };
    f.restore(krate);
    krate.visit(&mut f)
}
