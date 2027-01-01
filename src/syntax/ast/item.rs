use crate::source::SourceSpan;
use indexmap::IndexSet;
use std::fmt;


use crate::typesys::*;
use super::{Decl, Stmt, Expr};

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct Item {
    pub span: Option<SourceSpan>,
    pub body: ItemBody,
    pub constraints: Vec<Constraint>,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum ItemBody {
    Decl(Decl),
    Stmt(Stmt),
    Expr(Expr),
}

impl Item {
    pub fn decl(d: Decl) -> Item {
        Item { span: None, body: ItemBody::Decl(d), constraints: vec![] }
    }
    pub fn stmt(s: Stmt) -> Item {
        Item { span: None, body: ItemBody::Stmt(s), constraints: vec![] }
    }
    pub fn expr(e: Expr) -> Item {
        Item { span: None, body: ItemBody::Expr(e), constraints: vec![] }
    }
    pub(crate) fn with_span(mut self, span: SourceSpan) -> Self {
        self.span = Some(span);
        self
    }
}

impl fmt::Debug for Item {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // Declaration display uses Debug for bodies that can contain nested items.
        f.debug_struct("Item")
            .field("body", &self.body)
            .field("constraints", &self.constraints)
            .finish()
    }
}

// ----------------------------------------------
// FreeTypeVars
impl FreeVars for Item {
    fn free_vars(&self, ctx: &mut UnifiedContext, acc: &mut IndexSet<Var>) {
        for c in &self.constraints {
            c.free_vars(ctx, acc);
        }
        match &self.body {
            ItemBody::Decl(_decl) => {}
            ItemBody::Stmt(stmt) => {
                stmt.free_vars(ctx, acc);
            }
            ItemBody::Expr(expr) => {
                expr.free_vars(ctx, acc);
            }
        }
    }
}

// ----------------------------------------------
// Repr
impl Repr for Item {
    fn repr(&self, ctx: &mut UnifiedContext) -> Self {
        let constraints = self.constraints.iter().map(|c| c.repr(ctx)).collect();
        let body = match &self.body {
            ItemBody::Decl(decl) => {
                let decl = decl.clone();
                ItemBody::Decl(decl)
            }
            ItemBody::Stmt(stmt) => {
                let stmt = stmt.repr(ctx);
                ItemBody::Stmt(stmt)
            }
            ItemBody::Expr(expr) => {
                let expr = expr.repr(ctx);
                ItemBody::Expr(expr)
            }
        };
        Item { span: self.span, body, constraints }
    }
}

// ----------------------------------------------
// ApplySubst
impl ApplySubst for Item {
    fn apply_subst(&self, subst: &Subst) -> Self {
        let constraints = self.constraints.iter().map(|c| c.apply_subst(subst)).collect();
        let body = match &self.body {
            ItemBody::Decl(decl) => {
                let decl = decl.clone();
                ItemBody::Decl(decl)
            }
            ItemBody::Stmt(stmt) => {
                let stmt = stmt.apply_subst(subst);
                ItemBody::Stmt(stmt)
            }
            ItemBody::Expr(expr) => {
                let expr = expr.apply_subst(subst);
                ItemBody::Expr(expr)
            }
        };
        Item { span: self.span, body, constraints }
    }
}

// ----------------------------------------------
// SchemePretty
impl RenameForPretty for Item {
    fn rename_var(&self, map: &mut VarNameMap) -> Self {
        let constraints = self.constraints.iter().map(|c| c.rename_var(map)).collect();
        let body = match &self.body {
            ItemBody::Decl(decl) => {
                let decl = decl.clone();
                ItemBody::Decl(decl)
            }
            ItemBody::Stmt(stmt) => {
                let stmt = stmt.rename_var(map);
                ItemBody::Stmt(stmt)
            }
            ItemBody::Expr(expr) => {
                let expr = expr.rename_var(map);
                ItemBody::Expr(expr)
            }
        };
        Item { span: self.span, body, constraints }
    }
}

// ----------------------------------------------
// Pretty

// ----------------------------------------------
// fmt::Display
impl fmt::Display for Item {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.body)
    }
}

impl fmt::Display for ItemBody {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            ItemBody::Decl(d) => write!(f, "{}", d),
            ItemBody::Stmt(s) => write!(f, "{}", s),
            ItemBody::Expr(e) => write!(f, "{}", e),
        }
    }
}
