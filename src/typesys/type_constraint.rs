use std::fmt;
use indexmap::IndexSet;

use crate::module::*;
use super::*;

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum TypeConstraint {
    TypeEq(Type, Type),
    // -- for MPTC (`trait`/`impl`) and Overloaded Function Template (`*let`) --
    TraitBound(TraitHead),
    Overloaded(Symbol, Type, Vec<SchemeTemplate<Type>>),
    // -- for *pure* Type
    // - The last expression of `proc! {...}`
    // - Argument of function application (`x` of `f x`)
    // - Arguments of any **pure** constructor expression
    //   - Function body of λ abstraction
    //   - ADT data constructor
    //   - array constructor
    //   - tuple constructor
    //   - record constructor
    Pure(Type),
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
            Self::Pure(ty) => {
                ty.free_vars(ctx, acc);
            }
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
            Self::Pure(ty) => {
                Self::Pure(ty.repr(ctx))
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
            Self::Pure(ty) => {
                let ty = ty.apply_subst(subst);
                Self::Pure(ty)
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
            Self::Pure(ty) => {
                let ty = ty.rename_var(map);
                Self::Pure(ty)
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
            Self::Pure(ty) => {
                format!("pure {}", ty.pretty())
            }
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
            Self::Pure(ty) => {
                write!(f, "pure {}", ty.pretty())
            }
        }
    }
}
