//! Standalone application of the candidates retained by name resolution.
use super::{DeclarationId, DeclarationNamespace, OverloadCandidate, OverloadCandidateError, PhoxEngine};
use crate::error::Error;
use crate::module::Symbol;
use crate::syntax::ast::{Expr, ExprBody, ExprField, ImplTemplate, TypedImpl};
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
        let mut constraints = implementation.head.head.params.iter().zip(&head.params)
            .map(|(actual, expected)| crate::typesys::Constraint::type_eq(actual, expected))
            .collect::<Vec<_>>();
        if let Some(ty) = record_type {
            constraints.push(crate::typesys::Constraint::type_eq(&impl_record_type(implementation), ty));
        }
        if let Some((member, ty)) = member_type {
            let actual = implementation.members.iter()
                .find(|entry| &entry.name == member)
                .expect("selected impl contains the declared member");
            constraints.push(Constraint::type_eq(&actual.ty, ty));
        }
        constraints
    }).map_err(CandidateApplicationError::Type)?;
    Ok(implementation.repr(&mut engine.ctx))
}

fn matching_impl(
    engine: &mut PhoxEngine,
    head: &TraitHead,
    record_type: Option<&Type>,
) -> Result<ImplTemplate, CandidateApplicationError> {
    let candidates = engine.impl_env.get_by_name(&head.name);
    let matches = matching_impls(engine, candidates, |ctx, implementation| {
        let actual = &implementation.head.head;
        actual.params.len() == head.params.len()
            && actual.params.iter().zip(&head.params).all(|(a, b)| ctx.ty.unify(a, b).is_ok())
            && record_type.is_none_or(|ty| ctx.ty.unify(&impl_record_type(implementation), ty).is_ok())
    });
    match matches.as_slice() {
        [] => Err(CandidateApplicationError::MissingImplementation(head.clone())),
        [template] => Ok(template.clone()),
        _ => Err(CandidateApplicationError::AmbiguousImplementation(head.clone())),
    }
}

fn select_impl(
    engine: &mut PhoxEngine,
    head: &TraitHead,
    record_type: Option<&Type>,
    member_type: Option<(&Symbol, &Type)>,
) -> Result<TypedImpl, CandidateApplicationError> {
    let template = matching_impl(engine, head, record_type)?;
    instantiate_impl(engine, &template, head, record_type, member_type)
}

/// Selection is performed on every application, including cache hits.
pub(crate) enum PreparedApplication {
    Starlet { candidate: OverloadCandidate, expected: Type },
    Method { template: ImplTemplate, head: TraitHead, member: Symbol, expected: Type },
    Record { template: ImplTemplate, head: TraitHead, expected: Type },
}

fn validate_impl(
    engine: &mut PhoxEngine, scheme: &crate::typesys::Scheme<TypedImpl>,
    head: &TraitHead, extra: Option<(Type, Type)>,
) -> Result<(), CandidateApplicationError> {
    let mut types = scheme.target.head.head.params.clone();
    if let Some((actual, _)) = &extra { types.push(actual.clone()); }
    let projected = crate::typesys::Scheme::new(scheme.vars.clone(), scheme.constraints.clone(), Type::Tuple(types));
    let (constraints, types) = projected.instantiate(&mut engine.ctx);
    let Type::Tuple(types) = types else { unreachable!() };
    let mut constraints = constraints.into_vec();
    constraints.extend(types.iter().zip(&head.params).map(|(a, b)| Constraint::type_eq(a, b)));
    if let Some((_, expected)) = extra {
        constraints.push(Constraint::type_eq(types.last().unwrap(), &expected));
    }
    solve(engine, constraints).map_err(CandidateApplicationError::Type)
}

impl PreparedApplication {
    pub(crate) fn specialize(self, engine: &mut PhoxEngine) -> Result<Expr, CandidateApplicationError> {
        match self {
            Self::Starlet { candidate, expected } => Ok(apply_one(engine, &candidate, &expected)?.expression),
            Self::Method { template, head, member, expected } => {
                let implementation = instantiate_impl(engine, &template, &head, None, Some((&member, &expected)))?;
                implementation.members.into_iter().find(|entry| entry.name == member)
                    .map(|entry| entry.expr).ok_or(CandidateApplicationError::NoMatchingCandidate)
            }
            Self::Record { template, head, expected } => {
                let implementation = instantiate_impl(engine, &template, &head, Some(&expected), None)?;
                Ok(Expr::record(implementation.members.into_iter()
                    .map(|member| ExprField::new(member.name.to_string(), member.expr)).collect()))
            }
        }
    }

    /// Recheck requirements even on a cache hit. Project only the types needed
    /// for the same equalities used by specialization, without copying bodies.
    pub(crate) fn validate(&self, engine: &mut PhoxEngine) -> Result<(), CandidateApplicationError> {
        match self {
            Self::Starlet { candidate, expected } => {
                let scheme = candidate.inference_scheme();
                let (constraints, ty) = scheme.scheme_ref().instantiate(&mut engine.ctx);
                engine.ctx.ty.unify(&ty, expected).map_err(CandidateApplicationError::Type)?;
                solve(engine, constraints.into_vec()).map_err(CandidateApplicationError::Type)
            }
            Self::Method { template, head, member, expected } => {
                let scheme = template.scheme_ref();
                let actual = scheme.target.members.iter().find(|entry| &entry.name == member)
                    .expect("selected impl contains the declared member").ty.clone();
                validate_impl(engine, scheme, head, Some((actual, expected.clone())))
            }
            Self::Record { template, head, expected } =>
                validate_impl(engine, template.scheme_ref(), head, Some((
                    impl_record_type(&template.scheme_ref().target), expected.clone()
                ))),
        }
    }

    pub(crate) fn closed(&self, ctx: &mut crate::typesys::UnifiedContext) -> bool {
        use crate::typesys::FreeVars;
        let mut vars = indexmap::IndexSet::new();
        let (quantified, constraints) = match self {
            Self::Starlet { candidate: OverloadCandidate::Starlet { template, .. }, .. } => {
                let scheme = template.scheme_ref();
                scheme.target.free_vars(ctx, &mut vars);
                (&scheme.vars, &scheme.constraints)
            }
            Self::Starlet { .. } => return false,
            Self::Method { template, .. } | Self::Record { template, .. } => {
                let scheme = template.scheme_ref();
                scheme.target.free_vars(ctx, &mut vars);
                (&scheme.vars, &scheme.constraints)
            }
        };
        if let Some(head) = &constraints.primary { head.free_vars(ctx, &mut vars); }
        for constraint in &constraints.requires { constraint.free_vars(ctx, &mut vars); }
        vars.iter().all(|v| quantified.contains(v))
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
            let expression = implementation
                .members
                .into_iter()
                .find(|entry| entry.name == member)
                .map(|entry| entry.expr)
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
                OverloadCandidateError::InvalidSourceSpan(span) =>
                    return CandidateApplicationError::Type(Error::InvalidSourceSpan(span)),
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

    pub(crate) fn prepare_reference(
        &mut self, ids: &[DeclarationId], head: Option<&TraitHead>, expected: &Type,
    ) -> Result<(DeclarationId, PreparedApplication), CandidateApplicationError> {
        if let Some(head) = head {
            let declaration = ids.iter().filter_map(|id| self.declaration_index().get(id))
                .find(|d| d.namespace == DeclarationNamespace::TraitMember && d.owner.as_ref() == Some(&head.name))
                .ok_or(CandidateApplicationError::NoMatchingCandidate)?;
            let id = ids.iter().find(|id| self.declaration_index().get(id).is_some_and(|d|
                d.namespace == DeclarationNamespace::TraitMember && d.owner.as_ref() == Some(&head.name)))
                .expect("located method declaration").clone();
            let member = Symbol::trait_member(&declaration.name);
            let template = matching_impl(self, head, None)?;
            Ok((id, PreparedApplication::Method {
                template, head: head.clone(), member, expected: expected.clone(),
            }))
        } else {
            let starlets: Vec<_> = ids.iter().filter(|id| self.declaration_index().get(id)
                .is_some_and(|d| d.namespace == DeclarationNamespace::Starlet)).cloned().collect();
            let candidates = self.overload_candidates(&starlets, &self.starlet_candidates)
                .map_err(|_| CandidateApplicationError::NoMatchingCandidate)?;
            let selected = self.constrain_overload_candidates(&candidates, expected)?;
            let candidate = candidates.into_iter().find(|c| c.id() == &selected)
                .ok_or(CandidateApplicationError::InvalidCandidate(selected.clone()))?;
            Ok((selected, PreparedApplication::Starlet { candidate, expected: expected.clone() }))
        }
    }

    pub(crate) fn prepare_record(
        &mut self, head: &TraitHead, expected: &Type,
    ) -> Result<PreparedApplication, CandidateApplicationError> {
        let template = matching_impl(self, head, Some(expected))?;
        Ok(PreparedApplication::Record { template, head: head.clone(), expected: expected.clone() })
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
                .map(|member| ExprField::new(member.name.to_string(), member.expr))
                .collect(),
        ))
    }
}
