//! Standalone application of the candidates retained by name resolution.
use super::{DeclarationId, DeclarationNamespace, OverloadCandidate, PhoxEngine};
use crate::error::Error;
use crate::module::Symbol;
use crate::syntax::ast::{Expr, ExprBody, ImplTemplate, TypedImpl};
use crate::typesys::{solve, Repr, TraitHead, Type};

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

// Trial unification and solving must not affect the caller's type variables.
fn trial<T>(engine: &mut PhoxEngine, f: impl FnOnce(&mut PhoxEngine) -> T) -> T {
    let saved = engine.ctx.clone();
    let result = f(engine);
    engine.ctx = saved;
    result
}

fn instantiate_impl(
    engine: &mut PhoxEngine,
    template: &ImplTemplate,
    head: &TraitHead,
    record_type: Option<&Type>,
) -> Result<TypedImpl, CandidateApplicationError> {
    let scheme = template.fresh_copy(&mut engine.ctx);
    let (constraints, implementation) = scheme.instantiate(&mut engine.ctx);
    let actual = &implementation.head;
    if actual.name != head.name || actual.params.len() != head.params.len() {
        return Err(CandidateApplicationError::MissingImplementation(
            head.clone(),
        ));
    }
    for (a, b) in actual.params.iter().zip(&head.params) {
        engine
            .ctx
            .ty
            .unify(a, b)
            .map_err(CandidateApplicationError::Type)?;
    }
    if let Some(record_type) = record_type {
        let fields = implementation
            .members
            .iter()
            .map(|(name, _, ty)| (name.to_string(), ty.clone()))
            .collect();
        engine
            .ctx
            .ty
            .unify(&Type::Record(fields), record_type)
            .map_err(CandidateApplicationError::Type)?;
    }
    solve(engine, constraints.into_vec()).map_err(CandidateApplicationError::Type)?;
    Ok(implementation.repr(&mut engine.ctx))
}

fn select_impl(
    engine: &mut PhoxEngine,
    head: &TraitHead,
    record_type: Option<&Type>,
) -> Result<TypedImpl, CandidateApplicationError> {
    let matches: Vec<_> = engine
        .impl_env
        .get_by_name(&head.name)
        .into_iter()
        .filter(|template| {
            trial(engine, |engine| {
                instantiate_impl(engine, template, head, record_type).is_ok()
            })
        })
        .collect();
    match matches.as_slice() {
        [] => Err(CandidateApplicationError::MissingImplementation(
            head.clone(),
        )),
        [template] => instantiate_impl(engine, template, head, record_type),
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
            let implementation = select_impl(engine, &head, None)?;
            let name = engine
                .declaration_index()
                .get(id)
                .filter(|declaration| declaration.owner.as_ref() == Some(owner))
                .ok_or_else(|| CandidateApplicationError::InvalidCandidate(id.clone()))?
                .name
                .clone();
            let member = Symbol::trait_member(name);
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

fn constrain_candidate(
    engine: &mut PhoxEngine,
    candidate: &OverloadCandidate,
    expected: &Type,
) -> Result<DeclarationId, CandidateApplicationError> {
    let id = match candidate {
        OverloadCandidate::TraitMember { id, .. } | OverloadCandidate::Starlet { id, .. } => id,
    };
    let declaration = engine
        .declaration_index()
        .get(id)
        .ok_or_else(|| CandidateApplicationError::InvalidCandidate(id.clone()))?;
    let valid = engine
        .declaration_index()
        .ids_in_namespace(
            &declaration.module,
            declaration.namespace,
            &declaration.name,
        )
        .contains(id)
        && match candidate {
            OverloadCandidate::TraitMember {
                owner, template, ..
            } => {
                declaration.namespace == DeclarationNamespace::TraitMember
                    && declaration.owner.as_ref() == Some(owner)
                    && template
                        .scheme_ref()
                        .constraints
                        .primary
                        .as_ref()
                        .is_some_and(|head| &head.name == owner)
            }
            OverloadCandidate::Starlet { template, .. } => {
                declaration.namespace == DeclarationNamespace::Starlet
                    && template.scheme_ref().target.name == declaration.symbol
            }
        };
    if !valid {
        return Err(CandidateApplicationError::InvalidCandidate(id.clone()));
    }
    let scheme = candidate.inference_scheme().fresh_copy(&mut engine.ctx);
    let (constraints, ty) = scheme.instantiate(&mut engine.ctx);
    engine
        .ctx
        .ty
        .unify(&ty, expected)
        .map_err(CandidateApplicationError::Type)?;
    // Include the primary trait bound. The legacy overloaded constraint
    // alone only compares target types and can discard that bound.
    solve(engine, constraints.into_vec()).map_err(CandidateApplicationError::Type)?;
    Ok(id.clone())
}

impl PhoxEngine {
    /// Constrain a sufficiently typed reference using only its resolved
    /// candidates. Return the selected ID for subsequent application.
    pub fn constrain_overload_candidates(
        &mut self,
        candidates: &[OverloadCandidate],
        expected: &Type,
    ) -> Result<DeclarationId, CandidateApplicationError> {
        let matches: Vec<_> = candidates
            .iter()
            .filter_map(|candidate| {
                trial(self, |engine| {
                    constrain_candidate(engine, candidate, expected)
                })
                .ok()
                .map(|id| (candidate, id))
            })
            .collect();
        match matches.as_slice() {
            [] => Err(CandidateApplicationError::NoMatchingCandidate),
            [(candidate, _)] => constrain_candidate(self, candidate, expected),
            _ => Err(CandidateApplicationError::AmbiguousCandidates(
                matches.into_iter().map(|(_, id)| id).collect(),
            )),
        }
    }

    /// Apply only the candidates attached to this reference. The expected
    /// type should be sufficiently constrained to select one implementation.
    pub fn apply_overload_candidates(
        &mut self,
        candidates: &[OverloadCandidate],
        expected: &Type,
    ) -> Result<AppliedOverload, CandidateApplicationError> {
        let matches: Vec<_> = candidates
            .iter()
            .filter(|candidate| {
                trial(self, |engine| {
                    apply_one(engine, candidate, expected).is_ok()
                })
            })
            .collect();
        match matches.as_slice() {
            [] => Err(CandidateApplicationError::NoMatchingCandidate),
            [candidate] => apply_one(self, candidate, expected),
            _ => Err(CandidateApplicationError::AmbiguousCandidates(
                matches
                    .iter()
                    .map(|c| match c {
                        OverloadCandidate::TraitMember { id, .. }
                        | OverloadCandidate::Starlet { id, .. } => id.clone(),
                    })
                    .collect(),
            )),
        }
    }

    /// Select one complete implementation for a trait record. All fields
    /// come from that same instantiated implementation.
    pub fn apply_trait_record(
        &mut self,
        head: &TraitHead,
        expected: &Type,
    ) -> Result<ExprBody, CandidateApplicationError> {
        let implementation = select_impl(self, head, Some(expected))?;
        Ok(ExprBody::Record(
            implementation
                .members
                .into_iter()
                .map(|(name, expression, _)| (name.to_string(), expression))
                .collect(),
        ))
    }
}
