//! Standalone application of the candidates retained by name resolution.
use super::{DeclarationId, DeclarationNamespace, OverloadCandidate, OverloadCandidateError, PhoxEngine};
use crate::error::Error;
use crate::module::Symbol;
use crate::syntax::ast::{Expr, ExprBody, ImplTemplate, TypedImpl};
use crate::typesys::{solve, solve_error, solve_with_residual_and_selections, OverloadSiteId, Repr, TraitHead, Type, TypeConstraint, Constraint};
use crate::typesys::{impl_record_type, matching_impls, specialize_impl};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CandidateApplicationError {
    NoMatchingCandidate,
    AmbiguousCandidates(Vec<DeclarationId>),
    MissingImplementation(TraitHead),
    AmbiguousImplementation(TraitHead),
    InvalidCandidate(DeclarationId),
    Type(Error),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AppliedOverload {
    pub id: DeclarationId,
    pub owner: Option<Symbol>,
    pub expression: Expr,
}

fn instantiate_impl(
    engine: &mut PhoxEngine,
    template: &ImplTemplate,
    head: &TraitHead,
    record_type: Option<&Type>,
    member_type: Option<(&Symbol, &Type)>,
) -> Result<TypedImpl, CandidateApplicationError> {
    let implementation = specialize_impl(engine, template, |implementation| {
        let mut constraints = implementation.head.params.iter().zip(&head.params)
            .map(|(actual, expected)| crate::typesys::Constraint::type_eq(actual, expected))
            .collect::<Vec<_>>();
        if let Some(ty) = record_type {
            constraints.push(crate::typesys::Constraint::type_eq(&impl_record_type(implementation), ty));
        }
        if let Some((member, ty)) = member_type {
            let (_, _, actual) = implementation.members.iter()
                .find(|(name, _, _)| name == member)
                .expect("selected impl contains the declared member");
            constraints.push(Constraint::type_eq(actual, ty));
        }
        constraints
    }).map_err(CandidateApplicationError::Type)?;
    Ok(implementation.repr(&mut engine.ctx))
}

fn select_impl(
    engine: &mut PhoxEngine,
    head: &TraitHead,
    record_type: Option<&Type>,
    member_type: Option<(&Symbol, &Type)>,
) -> Result<TypedImpl, CandidateApplicationError> {
    let candidates = engine.impl_env.get_by_name(&head.name);
    let matches = matching_impls(engine, candidates, |ctx, implementation| {
        let actual = &implementation.head;
        actual.params.len() == head.params.len()
            && actual.params.iter().zip(&head.params).all(|(a, b)| ctx.ty.unify(a, b).is_ok())
            && record_type.is_none_or(|ty| ctx.ty.unify(&impl_record_type(implementation), ty).is_ok())
    });
    match matches.as_slice() {
        [] => Err(CandidateApplicationError::MissingImplementation(
            head.clone(),
        )),
        [template] => instantiate_impl(engine, template, head, record_type, member_type),
        _ => Err(CandidateApplicationError::AmbiguousImplementation(
            head.clone(),
        )),
    }
}

fn apply_one(
    engine: &mut PhoxEngine,
    candidate: &OverloadCandidate,
    expected: &Type,
) -> Result<AppliedOverload, CandidateApplicationError> {
    let (id, namespace) = match candidate {
        OverloadCandidate::Starlet { id, .. } => (id, DeclarationNamespace::Starlet),
        OverloadCandidate::TraitMember { id, .. } => (id, DeclarationNamespace::TraitMember),
    };
    let declaration = engine
        .declaration_index()
        .get(id)
        .filter(|d| {
            d.namespace == namespace
                && engine
                    .declaration_index()
                    .ids_in_namespace(&d.module, namespace, &d.name)
                    .contains(id)
        })
        .ok_or_else(|| CandidateApplicationError::InvalidCandidate(id.clone()))?;
    match candidate {
        OverloadCandidate::Starlet { id, template } => {
            if template.scheme_ref().target.name != declaration.symbol {
                return Err(CandidateApplicationError::InvalidCandidate(id.clone()));
            }
            let scheme = template.fresh_copy(&mut engine.ctx);
            let (constraints, starlet) = scheme.instantiate(&mut engine.ctx);
            engine
                .ctx
                .ty
                .unify(&starlet.ty, expected)
                .map_err(CandidateApplicationError::Type)?;
            solve(engine, constraints.into_vec()).map_err(CandidateApplicationError::Type)?;
            Ok(AppliedOverload {
                id: id.clone(),
                owner: None,
                expression: starlet.expr.repr(&mut engine.ctx),
            })
        }
        OverloadCandidate::TraitMember {
            id,
            owner,
            template,
        } => {
            if declaration.owner.as_ref() != Some(owner) {
                return Err(CandidateApplicationError::InvalidCandidate(id.clone()));
            }
            let scheme = template.fresh_copy(&mut engine.ctx);
            let (constraints, ty) = scheme.instantiate(&mut engine.ctx);
            let head = constraints
                .primary
                .as_ref()
                .filter(|head| &head.name == owner)
                .ok_or_else(|| CandidateApplicationError::InvalidCandidate(id.clone()))?
                .as_ref()
                .clone();
            engine
                .ctx
                .ty
                .unify(&ty, expected)
                .map_err(CandidateApplicationError::Type)?;
            solve(engine, constraints.into_vec()).map_err(CandidateApplicationError::Type)?;
            let head = head.repr(&mut engine.ctx);
            let name = engine
                .declaration_index()
                .get(id)
                .filter(|declaration| declaration.owner.as_ref() == Some(owner))
                .ok_or_else(|| CandidateApplicationError::InvalidCandidate(id.clone()))?
                .name
                .clone();
            let member = Symbol::trait_member(name);
            let implementation = select_impl(engine, &head, None, Some((&member, expected)))?;
            let (_, expression, _) = implementation
                .members
                .into_iter()
                .find(|(symbol, _, _)| symbol == &member)
                .ok_or_else(|| CandidateApplicationError::InvalidCandidate(id.clone()))?;
            Ok(AppliedOverload {
                id: id.clone(),
                owner: Some(owner.clone()),
                expression,
            })
        }
    }
}

impl PhoxEngine {
    /// Constrain a sufficiently typed reference using only its resolved
    /// candidates. Return the selected ID for subsequent application.
    pub fn constrain_overload_candidates(
        &mut self,
        candidates: &[OverloadCandidate],
        expected: &Type,
    ) -> Result<DeclarationId, CandidateApplicationError> {
        let first = candidates.first().ok_or(CandidateApplicationError::NoMatchingCandidate)?;
        let symbol = self.declaration_index().get(first.id())
            .ok_or_else(|| CandidateApplicationError::InvalidCandidate(first.id().clone()))?
            .symbol.clone();
        let constraint = OverloadCandidate::resolved_constraint(
            self, OverloadSiteId(0), &symbol, expected, candidates,
        ).map_err(|error| {
            let id = match error {
                OverloadCandidateError::UnknownDeclaration(id)
                | OverloadCandidateError::InactiveDeclaration(id)
                | OverloadCandidateError::WrongNamespace(id)
                | OverloadCandidateError::MissingOwner(id)
                | OverloadCandidateError::MissingTraitScheme(id)
                | OverloadCandidateError::AmbiguousTraitScheme(id)
                | OverloadCandidateError::MissingStarlet(id)
                | OverloadCandidateError::MismatchedStarlet(id)
                | OverloadCandidateError::DuplicateStarlet(id)
                | OverloadCandidateError::InvalidCandidate(id) => id,
            };
            CandidateApplicationError::InvalidCandidate(id)
        })?;
        let (pending, selections) = solve_with_residual_and_selections(self, vec![constraint])
            .map_err(|error| match error {
                Error::NoMatchingOverload(_) => CandidateApplicationError::NoMatchingCandidate,
                other => CandidateApplicationError::Type(other),
            })?;
        if let Some(ids) = pending.iter().find_map(|constraint| match constraint {
            Constraint::Ty(TypeConstraint::ResolvedOverloaded(_, _, _, choices, _)) =>
                Some(choices.iter().map(|candidate| candidate.declaration.clone()).collect::<Vec<_>>()),
            _ => None,
        }) {
            return Err(CandidateApplicationError::AmbiguousCandidates(ids));
        }
        solve_error(self, pending).map_err(CandidateApplicationError::Type)?;
        selections.first().map(|s| s.declaration.clone())
            .ok_or(CandidateApplicationError::NoMatchingCandidate)
    }

    /// Apply only the candidates attached to this reference. The expected
    /// type should be sufficiently constrained to select one implementation.
    pub fn apply_overload_candidates(
        &mut self,
        candidates: &[OverloadCandidate],
        expected: &Type,
    ) -> Result<AppliedOverload, CandidateApplicationError> {
        let selected = self.constrain_overload_candidates(candidates, expected)?;
        let candidate = candidates.iter().find(|candidate| candidate.id() == &selected)
            .ok_or_else(|| CandidateApplicationError::InvalidCandidate(selected.clone()))?;
        apply_one(self, candidate, expected)
    }

    /// Apply a reference within its resolved declaration set. The method
    /// head is inferred type information, including parameters absent from
    /// the member type. Impl identity is deliberately reconstructed here.
    pub(crate) fn apply_indexed_reference(
        &mut self,
        ids: &[DeclarationId],
        method_head: Option<&TraitHead>,
        expected: &Type,
    ) -> Result<Expr, CandidateApplicationError> {
        if let Some(head) = method_head {
            let declaration = ids.iter().filter_map(|id| self.declaration_index().get(id))
                .find(|d| d.namespace == DeclarationNamespace::TraitMember && d.owner.as_ref() == Some(&head.name))
                .ok_or(CandidateApplicationError::NoMatchingCandidate)?;
            let member = Symbol::trait_member(&declaration.name);
            let implementation = select_impl(self, head, None, Some((&member, expected)))?;
            return implementation.members.into_iter().find(|(name, _, _)| *name == member)
                .map(|(_, expr, _)| expr).ok_or(CandidateApplicationError::NoMatchingCandidate);
        }
        let starlets: Vec<_> = ids.iter().filter(|id| self.declaration_index().get(id)
            .is_some_and(|d| d.namespace == DeclarationNamespace::Starlet)).cloned().collect();
        let candidates = self.overload_candidates(&starlets, &self.indexed_starlet_candidates)
            .map_err(|_| CandidateApplicationError::NoMatchingCandidate)?;
        self.apply_overload_candidates(&candidates, expected).map(|applied| applied.expression)
    }

    /// Select one complete implementation for a trait record. All fields
    /// come from that same instantiated implementation.
    pub fn apply_trait_record(
        &mut self,
        head: &TraitHead,
        expected: &Type,
    ) -> Result<ExprBody, CandidateApplicationError> {
        let implementation = select_impl(self, head, Some(expected), None)?;
        Ok(ExprBody::Record(
            implementation
                .members
                .into_iter()
                .map(|(name, expression, _)| (name.to_string(), expression))
                .collect(),
        ))
    }
}
