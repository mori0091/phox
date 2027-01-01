//! Transfer resolved overload candidates to the existing type environments.
use std::collections::HashMap;

use super::{source_positions, Declaration, DeclarationId, DeclarationNamespace, PhoxEngine};
use crate::module::Symbol;
use crate::syntax::ast::TypedStarlet;
use crate::typesys::{Constraint, OverloadSiteId, ResolvedOverloadCandidate, Scheme, SchemeTemplate, Type};

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum OverloadCandidateError {
    UnknownDeclaration(DeclarationId),
    InactiveDeclaration(DeclarationId),
    WrongNamespace(DeclarationId),
    MissingOwner(DeclarationId),
    MissingTraitScheme(DeclarationId),
    AmbiguousTraitScheme(DeclarationId),
    MissingStarlet(DeclarationId),
    MismatchedStarlet(DeclarationId),
    DuplicateStarlet(DeclarationId),
    InvalidCandidate(DeclarationId),
    InvalidSourceSpan(crate::source::SourceSpan),
}

/// Typed Starlet occurrences must be associated while their source identity
/// is known. StarletEnv does not distinguish declarations by occurrence.
#[derive(Default)]
#[derive(Clone)]
pub struct StarletCandidates {
    templates: HashMap<DeclarationId, SchemeTemplate<TypedStarlet>>,
}

impl StarletCandidates {
    #[cfg(test)]
    pub(super) fn template(&self, id: &DeclarationId) -> Option<&SchemeTemplate<TypedStarlet>> {
        self.templates.get(id)
    }

    pub fn register(
        &mut self,
        engine: &PhoxEngine,
        id: &DeclarationId,
        template: SchemeTemplate<TypedStarlet>,
    ) -> Result<(), OverloadCandidateError> {
        let declaration = active_declaration(engine, id)?;
        if declaration.namespace != DeclarationNamespace::Starlet {
            return Err(OverloadCandidateError::WrongNamespace(id.clone()));
        }
        if template.scheme_ref().target.name != declaration.symbol {
            return Err(OverloadCandidateError::MismatchedStarlet(id.clone()));
        }
        if self.templates.contains_key(id) {
            return Err(OverloadCandidateError::DuplicateStarlet(id.clone()));
        }
        validate_starlet(engine, &template)?;
        self.templates.insert(id.clone(), template);
        Ok(())
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum OverloadCandidate {
    TraitMember {
        id: DeclarationId,
        owner: Symbol,
        template: SchemeTemplate<Type>,
    },
    Starlet {
        id: DeclarationId,
        template: SchemeTemplate<TypedStarlet>,
    },
}

impl OverloadCandidate {
    pub fn id(&self) -> &DeclarationId {
        match self {
            Self::TraitMember { id, .. } | Self::Starlet { id, .. } => id,
        }
    }

    /// Construct a solver constraint without losing the source occurrences.
    /// The caller owns the site ID and the original candidates for application.
    pub fn resolved_constraint(
        engine: &PhoxEngine,
        site: OverloadSiteId,
        symbol: &Symbol,
        ty: &Type,
        candidates: &[Self],
    ) -> Result<Constraint, OverloadCandidateError> {
        let mut schemes = Vec::new();
        for candidate in candidates {
            let id = candidate.id();
            let declaration = active_declaration(engine, id)?;
            match candidate {
                Self::TraitMember { owner, .. }
                    if declaration.namespace == DeclarationNamespace::TraitMember
                        && declaration.owner.as_ref() == Some(owner) =>
                {
                    // Restrict implementation schemes to the resolved owner.
                    let member = Symbol::trait_member(&declaration.name);
                    for implementation in engine.impl_env.get_by_name(owner) {
                        let scheme = implementation.scheme_ref().get_member_scheme(&member)
                            .ok_or_else(|| OverloadCandidateError::MissingTraitScheme(id.clone()))?;
                        schemes.push(ResolvedOverloadCandidate {
                            declaration: id.clone(),
                            scheme: SchemeTemplate::new(scheme),
                        });
                    }
                }
                Self::Starlet { template, .. }
                    if declaration.namespace == DeclarationNamespace::Starlet
                        && template.scheme_ref().target.name == declaration.symbol =>
                {
                    validate_starlet(engine, template)?;
                    schemes.push(ResolvedOverloadCandidate {
                        declaration: id.clone(), scheme: candidate.inference_scheme(),
                    });
                }
                _ => return Err(OverloadCandidateError::InvalidCandidate(id.clone())),
            }
        }
        Ok(Constraint::resolved_overload_candidates(site, symbol, ty, schemes))
    }

    /// Project the type and constraints for the existing overload solver.
    /// The candidate retains its identity and, for Starlets, its body.
    pub fn inference_scheme(&self) -> SchemeTemplate<Type> {
        match self {
            Self::TraitMember { template, .. } => template.clone(),
            Self::Starlet { template, .. } => {
                let scheme = template.scheme_ref();
                SchemeTemplate::new(Scheme {
                    vars: scheme.vars.clone(),
                    constraints: scheme.constraints.clone(),
                    target: scheme.target.ty.clone(),
                })
            }
        }
    }
}

fn validate_starlet(
    engine: &PhoxEngine,
    template: &SchemeTemplate<TypedStarlet>,
) -> Result<(), OverloadCandidateError> {
    source_positions::validate(engine.source_map()).typed_starlet(&template.scheme_ref().target)
        .map_err(OverloadCandidateError::InvalidSourceSpan)
}

fn active_declaration<'a>(
    engine: &'a PhoxEngine,
    id: &DeclarationId,
) -> Result<&'a Declaration, OverloadCandidateError> {
    let declaration = engine
        .declaration_index()
        .get(id)
        .ok_or_else(|| OverloadCandidateError::UnknownDeclaration(id.clone()))?;
    if !engine
        .declaration_index()
        .ids_in_namespace(
            &declaration.module,
            declaration.namespace,
            &declaration.name,
        )
        .contains(id)
    {
        return Err(OverloadCandidateError::InactiveDeclaration(id.clone()));
    }
    Ok(declaration)
}

impl PhoxEngine {
    /// Retrieve the typed candidates selected by name resolution. This does
    /// not select an overload or modify the compiler's environments.
    pub fn overload_candidates(
        &self,
        ids: &[DeclarationId],
        starlets: &StarletCandidates,
    ) -> Result<Vec<OverloadCandidate>, OverloadCandidateError> {
        ids.iter()
            .map(|id| {
                let declaration = active_declaration(self, id)?;
                match declaration.namespace {
                    DeclarationNamespace::TraitMember => {
                        let owner = declaration
                            .owner
                            .as_ref()
                            .ok_or_else(|| OverloadCandidateError::MissingOwner(id.clone()))?;
                        let schemes = self
                            .module_infer_ctxs
                            .get(&declaration.module)
                            .and_then(|ctx| {
                                ctx.get_trait_member_schemes(&Symbol::trait_member(
                                    &declaration.name,
                                ))
                            })
                            .ok_or_else(|| {
                                OverloadCandidateError::MissingTraitScheme(id.clone())
                            })?;
                        let mut matches = schemes.into_iter().filter(|scheme| {
                            scheme
                                .scheme_ref()
                                .constraints
                                .primary
                                .as_ref()
                                .is_some_and(|head| &head.name == owner)
                        });
                        let template = matches.next().ok_or_else(|| {
                            OverloadCandidateError::MissingTraitScheme(id.clone())
                        })?;
                        if matches.next().is_some() {
                            return Err(OverloadCandidateError::AmbiguousTraitScheme(id.clone()));
                        }
                        Ok(OverloadCandidate::TraitMember {
                            id: id.clone(),
                            owner: owner.clone(),
                            template,
                        })
                    }
                    DeclarationNamespace::Starlet => {
                        let template = starlets
                            .templates
                            .get(id)
                            .ok_or_else(|| OverloadCandidateError::MissingStarlet(id.clone()))?;
                        validate_starlet(self, template)?;
                        Ok(OverloadCandidate::Starlet {
                            id: id.clone(),
                            template: template.clone(),
                        })
                    }
                    _ => Err(OverloadCandidateError::WrongNamespace(id.clone())),
                }
            })
            .collect()
    }
}
