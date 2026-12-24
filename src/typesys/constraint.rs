use std::fmt;
use indexmap::IndexSet;

use crate::module::*;
use super::*;

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum Constraint {
    Ty(TypeConstraint),
    // Row(RowConstraint),
    // Nat(NatConstraint),
}

impl Constraint {
    pub fn type_eq(t1: &Type, t2: &Type) -> Self {
        Self::Ty(TypeConstraint::TypeEq(t1.clone(), t2.clone()))
    }
    pub fn trait_bound(head: &TraitHead) -> Self {
        Self::Ty(TypeConstraint::TraitBound(head.clone()))
    }
    pub fn overloaded(name: &Symbol, ty: &Type, tmpls: &Vec<SchemeTemplate<Type>>) -> Self {
        Self::Ty(TypeConstraint::Overloaded(name.clone(), ty.clone(), tmpls.clone()))
    }
    pub fn resolved_overloaded(
        site: OverloadSiteId,
        name: &Symbol,
        ty: &Type,
        candidates: Vec<(DeclarationId, SchemeTemplate<Type>)>,
    ) -> Self {
        Self::resolved_overload_candidates(site, name, ty, candidates.into_iter().map(Into::into).collect())
    }
    pub fn resolved_overload_candidates(
        site: OverloadSiteId,
        name: &Symbol,
        ty: &Type,
        candidates: Vec<ResolvedOverloadCandidate>,
    ) -> Self {
        let single = candidates.len() == 1;
        Self::Ty(TypeConstraint::ResolvedOverloaded(site, name.clone(), ty.clone(), candidates, single))
    }
}

impl FreeVars for Constraint {
    fn free_vars(&self, ctx: &mut UnifiedContext, acc: &mut IndexSet<Var>) {
        match self {
            Self::Ty(c) => c.free_vars(ctx, acc)
        }
    }
}

impl ApplySubst for Constraint {
    fn apply_subst(&self, subst: &Subst) -> Self {
        match self {
            Self::Ty(c) => Self::Ty(c.apply_subst(subst))
        }
    }
}

impl RenameForPretty for Constraint {
    fn rename_var(&self, map: &mut VarNameMap) -> Self {
        match self {
            Self::Ty(c) => Self::Ty(c.rename_var(map))
        }
    }
}

impl Repr for Constraint {
    fn repr(&self, ctx: &mut UnifiedContext) -> Self {
        match self {
            Self::Ty(c) => Self::Ty(c.repr(ctx))
        }
    }
}

impl Pretty for Constraint {
    fn pretty(&self) -> String {
        match self {
            Self::Ty(c) => c.pretty()
        }
    }
}

impl fmt::Display for Constraint {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Ty(c) => write!(f, "{}", c)
        }
    }
}
