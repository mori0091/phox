use indexmap::IndexSet;

use crate::api::PhoxEngine;
use crate::syntax::ast::*;
use crate::module::*;
use super::*;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct OverloadSelection {
    pub site: OverloadSiteId,
    pub declaration: DeclarationId,
    pub implementation: Option<ImplHandle>,
    /// Maps the original template's quantified variables to variables in
    /// the real inference context. Resolve after subsequent unification.
    pub substitution: Subst,
}

impl OverloadSelection {
    pub fn resolved_substitution(&self, ctx: &mut UnifiedContext) -> Subst {
        self.substitution.iter().map(|(var, ty)| (*var, ty.repr(ctx))).collect()
    }
}

pub fn solve(
    phox: &mut PhoxEngine,
    constraints: Vec<Constraint>,
) -> Result<(), Error> {
    let pending = solve_with_residual(phox, constraints)?;
    solve_error(phox, pending)
}

pub fn solve_with_residual(
    phox: &mut PhoxEngine,
    constraints: Vec<Constraint>,
) -> Result<Vec<Constraint>, Error> {
    if phox.indexed_overloads_active() {
        let (pending, selections) = solve_constraints(phox, constraints, true)?;
        phox.record_overload_selections(selections)?;
        Ok(pending)
    } else {
        Ok(solve_constraints(phox, constraints, false)?.0)
    }
}

/// Solve as usual while reporting the identities selected for resolved
/// overloads. Keep selections with the corresponding inference run.
pub fn solve_with_residual_and_selections(
    phox: &mut PhoxEngine,
    constraints: Vec<Constraint>,
) -> Result<(Vec<Constraint>, Vec<OverloadSelection>), Error> {
    solve_constraints(phox, constraints, true)
}

fn solve_constraints(
    phox: &mut PhoxEngine,
    constraints: Vec<Constraint>,
    track_selections: bool,
) -> Result<(Vec<Constraint>, Vec<OverloadSelection>), Error> {
    let mut worklist = Vec::new();
    let mut pending = constraints;
    let mut selections = Vec::new();
    let mut changed = true;
    while changed {
        worklist.extend(pending.drain(..));
        changed = false;
        while let Some(constraint) = worklist.pop() {
            let response = match constraint {
                Constraint::Ty(TypeConstraint::ResolvedOverloaded(site, sym, ty, candidates, single)) => {
                    if !track_selections {
                        return Err(Error::UntrackedOverloadSelection(site));
                    }
                    let (response, selected) = solve_resolved_overloaded(phox, site, sym, ty, candidates, single)?;
                    if let Some(selection) = selected {
                        selections.push(selection);
                    }
                    response
                }
                other => other.solve(phox)?,
            };
            match response {
                Response::Done => {
                    changed = true;
                }
                Response::Progressed(cs) => {
                    changed = true;
                    pending.extend(cs);
                }
                Response::Defered(cs) => {
                    pending.extend(cs);
                }
            }
        }
    }
    Ok((pending, selections))
}

pub fn solve_error(
    phox: &mut PhoxEngine,
    pending: Vec<Constraint>,
) -> Result<(), Error> {
    if !pending.is_empty() {
        Err(pending[0].clone().error(phox))
    }
    else {
        Ok(())
    }
}

// -------------------------------------------------------------
pub enum Response<T> {
    Done,
    Progressed(T),
    Defered(T),
}

pub type SolverResult = Result<Response<Vec<Constraint>>, Error>;

pub trait Solver {
    fn solve(self, phox: &mut PhoxEngine) -> SolverResult;
    fn error(self, phox: &mut PhoxEngine) -> Error;
}

// -------------------------------------------------------------
impl Solver for Constraint {
    fn solve(self, phox: &mut PhoxEngine) -> SolverResult {
        match self {
            Constraint::Ty(c) => c.solve(phox),
            // Constraint::Row(c) => c.solve(phox),
        }
    }
    fn error(self, phox: &mut PhoxEngine) -> Error {
        match self {
            Constraint::Ty(c) => c.error(phox),
            // Constraint::Row(c) => c.error(phox),
        }
    }
}

// -------------------------------------------------------------
impl Solver for TypeConstraint {
    fn solve(self, phox: &mut PhoxEngine) -> SolverResult {
        match &self {
            TypeConstraint::TypeEq(t1, t2) => {
                phox.ctx.ty.unify(&t1, &t2)?;
                Ok(Response::Done)
            }
            TypeConstraint::TraitBound(head) => {
                let mut fv = IndexSet::new();
                head.free_vars(&mut phox.ctx, &mut fv);

                if fv.iter().any(|v| phox.ctx.non_touchable.contains(v)) {
                    Ok(Response::Defered(vec![Constraint::Ty(self)]))
                }
                else if let Ok(cs) = solve_trait_bound(phox, &head) {
                    Ok(Response::Progressed(cs))
                }
                else {
                    Ok(Response::Defered(vec![Constraint::Ty(self)]))
                }
            }
            TypeConstraint::Overloaded(sym, ty, sch_tmpls) => {
                let repr_ty = ty.repr(&mut phox.ctx);
                let cs = solve_overloaded(phox, &sym, &repr_ty, &sch_tmpls)?;
                if repr_ty != *ty {
                    Ok(Response::Progressed(cs))
                }
                else {
                    Ok(Response::Defered(cs))
                }
            }
            TypeConstraint::ResolvedOverloaded(site, _, _, _, _) => Err(Error::UntrackedOverloadSelection(*site)),
        }
    }

    fn error(self, phox: &mut PhoxEngine) -> Error {
        match self {
            TypeConstraint::TypeEq(t1, t2) => {
                Error::TypeMismatch(t1, t2)
            },
            TypeConstraint::TraitBound(head) => {
                let candidates = lookup_impls_by_trait_head(phox, &head);
                if candidates.is_empty() {
                    Error::MissingImpl(head)
                }
                else {
                    let mut dummy_ctx = phox.ctx.clone();
                    let cands = candidates.iter().map(
                        |tmpl| {
                            let sch = tmpl.fresh_copy(&mut dummy_ctx);
                            Scheme {
                                vars: vec![],
                                constraints: sch.constraints.clone(),
                                target: sch.target.head.clone()
                            }
                        }
                    ).collect();
                    Error::AmbiguousImpl {
                        trait_head: head,
                        candidates: cands,
                    }
                }
            },
            TypeConstraint::Overloaded(sym, ty, sch_tmpls) => {
                if ty.contains_type_var() {
                    Error::AmbiguousVariable {
                        name: sym,
                        candidates: sch_tmpls
                            .iter()
                            .map(|tmpl| tmpl.fresh_copy(&mut phox.ctx))
                            .collect(),
                    }
                }
                else {
                    Error::NoMatchingOverload(Expr {
                        span: (0,0), // \TODO unused yet
                        body: ExprBody::Var(sym),
                        ty: Some(ty),
                        ty_annotated: None,
                        overload_site: None,
                    })
                }
            },
            TypeConstraint::ResolvedOverloaded(_, sym, ty, candidates, _) => {
                TypeConstraint::Overloaded(sym, ty, candidates.into_iter().map(|candidate| candidate.scheme).collect()).error(phox)
            }
        }
    }
}

// -------------------------------------------------------------
fn solve_trait_bound(
    phox: &mut PhoxEngine,
    head: &TraitHead
) -> Result<Vec<Constraint>, Error> {
    let candidates = lookup_impls_by_trait_head(phox, &head);
    match candidates.len() {
        0 => Err(Error::MissingImpl(head.clone())),
        1 => {
            let tmpl = &candidates[0];
            let sch = tmpl.fresh_copy(&mut phox.ctx);
            let (constraints, typed_impl) = sch.instantiate(&mut phox.ctx);
            let mut cs = head.params
                             .iter()
                             .zip(typed_impl.head.params.iter())
                             .map(|(t1, t2)| Constraint::type_eq(t1, t2))
                             .collect::<Vec<_>>();
            cs.extend(constraints.into_vec());
            Ok(cs)
        }
        _ => {
            // eprintln!("** solve_trait_bound ** {:?}", head);
            let mut dummy_ctx = phox.ctx.clone();
            let cands = candidates.iter().map(
                |tmpl| {
                    let sch = tmpl.fresh_copy(&mut dummy_ctx);
                    Scheme {
                        vars: vec![],
                        constraints: sch.constraints.clone(),
                        target: sch.target.head.clone()
                    }
                }
            ).collect();
            Err(Error::AmbiguousImpl {
                trait_head: head.clone(),
                candidates: cands,
            })
        }
    }
}

fn lookup_impls_by_trait_head(
    phox: &mut PhoxEngine,
    head: &TraitHead
) -> Vec<SchemeTemplate<TypedImpl>> {
    let mut candidates = Vec::new();
    for tmpl in phox.impl_env.iter() {
        let sch = tmpl.scheme_ref();
        if head.name == sch.target.head.name
            && head.params.len() == sch.target.head.params.len()
        {
            let mut try_ctx = phox.ctx.clone();
            let sch = tmpl.fresh_copy(&mut try_ctx);
            let (_, typed_impl) = sch.instantiate(&mut try_ctx);
            let ok = head.params
                .iter()
                .zip(typed_impl.head.params.iter())
                .all(|(t1, t2)| try_ctx.ty.unify(t1, t2).is_ok());
            if ok {
                candidates.push(tmpl.clone())
            }
        }
    }
    candidates
}

fn solve_overloaded(
    phox: &mut PhoxEngine,
    sym: &Symbol,
    ty: &Type,
    sch_tmpls: &Vec<SchemeTemplate<Type>>,
) -> Result<Vec<Constraint>, Error> {
    let matches = matching_overloads(phox, ty, sch_tmpls.iter());
    if matches.is_empty() {
        return Err(Error::NoMatchingOverload(Expr {
            span: (0,0),
            body: ExprBody::Var(sym.clone()),
            ty: Some(ty.clone()),
            ty_annotated: None,
            overload_site: None,
        }));
    }
    if matches.len() > 1 {
        let tmpls = matches.into_iter().map(|i| sch_tmpls[i].clone()).collect();
        return Ok(vec![Constraint::overloaded(sym, ty, &tmpls)]);
    }
    apply_overload_scheme(phox, ty, &sch_tmpls[matches[0]], false)
}

fn matching_overloads<'a>(
    phox: &mut PhoxEngine,
    ty: &Type,
    schemes: impl Iterator<Item = &'a SchemeTemplate<Type>>,
) -> Vec<usize> {
    let mut candidates = Vec::new();
    for (index, cand_tmpl) in schemes.enumerate() {
        let mut try_ctx = phox.ctx.clone();
        let cand = cand_tmpl.fresh_copy(&mut try_ctx);
        let (_, ty_inst) = &cand.instantiate(&mut try_ctx);
        if try_ctx.ty.unify(ty, ty_inst).is_ok() {
            candidates.push(index);
        }
    }
    candidates
}

fn apply_overload_scheme(
    phox: &mut PhoxEngine,
    ty: &Type,
    template: &SchemeTemplate<Type>,
    include_primary: bool,
) -> Result<Vec<Constraint>, Error> {
    let winner = template.fresh_copy(&mut phox.ctx);
    let (constraints, ty_inst) = winner.instantiate(&mut phox.ctx);
    phox.ctx.ty.unify(ty, &ty_inst)?;
    Ok(if include_primary { constraints.into_vec() } else { constraints.into_vec_for_trait_record() })
}

fn solve_resolved_overloaded(
    phox: &mut PhoxEngine,
    site: OverloadSiteId,
    sym: Symbol,
    ty: Type,
    candidates: Vec<ResolvedOverloadCandidate>,
    single: bool,
) -> Result<(Response<Vec<Constraint>>, Option<OverloadSelection>), Error> {
    let repr_ty = ty.repr(&mut phox.ctx);
    let matches = matching_overloads(phox, &repr_ty, candidates.iter().map(|candidate| &candidate.scheme));
    if matches.is_empty() {
        return Err(Error::NoMatchingOverload(Expr {
            span: (0,0), // \TODO unused yet
            body: ExprBody::Var(sym),
            ty: Some(repr_ty),
            ty_annotated: None,
            overload_site: Some(site),
        }));
    }
    if matches.len() > 1 {
        let narrowed = matches.into_iter().map(|i| candidates[i].clone()).collect();
        let constraint = Constraint::Ty(TypeConstraint::ResolvedOverloaded(site, sym, repr_ty.clone(), narrowed, single));
        let cs = vec![constraint];
        return Ok((if repr_ty != ty { Response::Progressed(cs) } else { Response::Defered(cs) }, None));
    }
    let candidate = &candidates[matches[0]];
    // Preserve infer_expr's singleton vs overloaded constraint handling.
    // Instantiate the original scheme in the real context. Its quantified
    // variables are also those of the full impl or Starlet template.
    let (substitution, constraints, ty_inst) =
        candidate.scheme.scheme_ref().instantiate_with_subst(&mut phox.ctx);
    phox.ctx.ty.unify(&repr_ty, &ty_inst)?;
    let constraints = if single { constraints.into_vec() } else { constraints.into_vec_for_trait_record() };
    let selection = OverloadSelection {
        site,
        declaration: candidate.declaration.clone(),
        implementation: candidate.implementation.clone(),
        substitution,
    };
    Ok((Response::Progressed(constraints), Some(selection)))
}
