use std::fmt;
use indexmap::IndexSet;

use crate::module::*;
use super::*;

/// Identifies one overload constraint occurrence within a caller's inference run.
/// The caller supplies distinct IDs for distinct reference occurrences.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct OverloadSiteId(pub u64);

/// The projected member scheme shares its quantified variables with the
/// registered impl. A Starlet or a standalone scheme has no impl handle.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct ResolvedOverloadCandidate {
    pub declaration: DeclarationId,
    pub scheme: SchemeTemplate<Type>,
    pub implementation: Option<ImplHandle>,
}

impl From<(DeclarationId, SchemeTemplate<Type>)> for ResolvedOverloadCandidate {
    fn from((declaration, scheme): (DeclarationId, SchemeTemplate<Type>)) -> Self {
        Self { declaration, scheme, implementation: None }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum TypeConstraint {
    TypeEq(Type, Type),
    // -- for MPTC (`trait`/`impl`) and Overloaded Function Template (`*let`) --
    TraitBound(TraitHead),
    Overloaded(Symbol, Type, Vec<SchemeTemplate<Type>>),
    /// Name resolution has restricted the candidates. Keep each declaration
    /// paired with its scheme while the solver narrows the set. The flag
    /// records the legacy singleton path before any narrowing.
    ResolvedOverloaded(OverloadSiteId, Symbol, Type, Vec<ResolvedOverloadCandidate>, bool),
}

// ----------------------------------------------
// FreeTypeVars
impl FreeVars for TypeConstraint {
    fn free_vars(&self, ctx: &mut UnifiedContext, acc: &mut IndexSet<Var>) {
        match self {
            Self::TraitBound(head) => {
                head.free_vars(ctx, acc);
            }
            Self::TypeEq(t1, t2) => {
                t1.free_vars(ctx, acc);
                t2.free_vars(ctx, acc);
            }
            Self::Overloaded(_sym, ty, _sch_tmpls) => {
                ty.free_vars(ctx, acc);
                // \NOTE Don't touch _sch_tmpls: Vec<SchemeTemplate<Type>>
            }
            Self::ResolvedOverloaded(_, _, ty, _, _) => ty.free_vars(ctx, acc),
        }
    }
}

// ----------------------------------------------
// Repr
impl Repr for TypeConstraint {
    fn repr(&self, ctx: &mut UnifiedContext) -> Self {
        match self {
            Self::TraitBound(head) => {
                Self::TraitBound(head.repr(ctx))
            }
            Self::TypeEq(t1, t2) => {
                Self::TypeEq(t1.repr(ctx), t2.repr(ctx))
            }
            Self::Overloaded(sym, ty, sch_tmpls) => {
                Self::Overloaded(sym.clone(), ty.repr(ctx), sch_tmpls.clone())
            }
            Self::ResolvedOverloaded(site, sym, ty, candidates, single) => {
                Self::ResolvedOverloaded(*site, sym.clone(), ty.repr(ctx), candidates.clone(), *single)
            }
        }
    }
}

// ----------------------------------------------
// ApplySubst
impl ApplySubst for TypeConstraint {
    fn apply_subst(&self, subst: &Subst) -> Self {
        match self {
            Self::TraitBound(head) => {
                let head = head.apply_subst(subst);
                Self::TraitBound(head)
            },
            Self::TypeEq(t1, t2) => {
                let t1 = t1.apply_subst(subst);
                let t2 = t2.apply_subst(subst);
                Self::TypeEq(t1, t2)
            },
            Self::Overloaded(sym, ty, sch_tmpls) => {
                let sym = sym.clone();
                let ty = ty.apply_subst(subst);
                let sch_tmpls = sch_tmpls.clone();
                Self::Overloaded(sym, ty, sch_tmpls)
            },
            Self::ResolvedOverloaded(site, sym, ty, candidates, single) => {
                Self::ResolvedOverloaded(*site, sym.clone(), ty.apply_subst(subst), candidates.clone(), *single)
            }
        }
    }
}

// ----------------------------------------------
// SchemePretty
impl RenameForPretty for TypeConstraint {
    fn rename_var(&self, map: &mut VarNameMap) -> Self {
        match self {
            Self::TraitBound(head) => {
                let head = head.rename_var(map);
                Self::TraitBound(head)
            }
            Self::TypeEq(t1, t2) => {
                let t1 = t1.rename_var(map);
                let t2 = t2.rename_var(map);
                Self::TypeEq(t1, t2)
            },
            Self::Overloaded(sym, ty, sch_tmpls) => {
                let sym = sym.clone();
                let ty = ty.rename_var(map);
                let sch_tmpls = sch_tmpls.clone();
                Self::Overloaded(sym, ty, sch_tmpls)
            },
            Self::ResolvedOverloaded(site, sym, ty, candidates, single) => {
                Self::ResolvedOverloaded(*site, sym.clone(), ty.rename_var(map), candidates.clone(), *single)
            }
        }
    }
}


// ----------------------------------------------
// Pretty
impl Pretty for TypeConstraint {
    fn pretty(&self) -> String {
        match self {
            Self::TraitBound(head) => {
                format!("{}", head.pretty())
            }
            Self::TypeEq(t1, t2) => {
                format!("{} == {}", t1.pretty(), t2.pretty())
            },
            Self::Overloaded(sym, _ty, _sch_tmpls) => {
                format!("<overloaded {}>", sym.pretty())
            },
            Self::ResolvedOverloaded(_, sym, _, _, _) => format!("<overloaded {}>", sym.pretty()),
        }
    }
}


// ----------------------------------------------
// fmt::Display
impl fmt::Display for TypeConstraint {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::TraitBound(head) => {
                write!(f, "{}", head)
            }
            Self::TypeEq(t1, t2) => {
                write!(f, "{} == {}", t1, t2)
            },
            Self::Overloaded(sym, _ty, _sch_tmpls) => {
                write!(f, "<overloaded {}>", sym.pretty())
            },
            Self::ResolvedOverloaded(_, sym, _, _, _) => write!(f, "<overloaded {}>", sym.pretty()),
        }
    }
}
