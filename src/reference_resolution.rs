//! Namespace lookup for references in the declaration and import indexes.
//!
//! Namespace lookup is shared with expression and pattern resolution.
//! Type based overload selection remains a later step.

use crate::api::{
    DeclarationId, DeclarationIndex, DeclarationNamespace, ImportConflict, ImportIndex,
    ImportTarget,
};
use crate::module::{Path, PathComponent};

/// The result of looking up one name in one declaration namespace.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ReferenceLookup {
    NotFound,
    Declaration(DeclarationId),
    /// Trait member or Starlet candidates awaiting type based selection.
    Overloads(Vec<DeclarationId>),
    /// Multiple ordinary declarations. Source position can matter for these.
    Candidates(Vec<DeclarationId>),
    /// A conflict recorded when the import index was built.
    Conflict(ImportConflict),
}

/// Look up a name in a module and its imports in the requested namespace.
pub fn lookup(
    declarations: &DeclarationIndex,
    imports: &ImportIndex,
    module: &Path,
    name: &str,
    namespace: DeclarationNamespace,
) -> ReferenceLookup {
    if let Some(conflict) = imports.conflicts().iter().find(|conflict| {
        conflict.module == *module
            && conflict.local_name == name
            && conflict.namespace == Some(namespace)
    }) {
        return ReferenceLookup::Conflict(conflict.clone());
    }

    let mut candidates = declarations.ids_in_namespace(module, namespace, name);
    let mut explicit = Vec::new();
    let mut wildcard = Vec::new();
    for (occurrence, binding) in imports.bindings_in(module).iter().enumerate() {
        let is_wildcard = matches!(binding.target, ImportTarget::Wildcard(_));
        let id = imports.binding_id(module, occurrence).unwrap();
        if binding.implicit && is_wildcard && !candidates.is_empty()
            && namespace != DeclarationNamespace::TraitMember
        {
            continue;
        }
        // Importing a trait exposes its members, including through re-exports.
        // Classify them with the binding so explicit imports retain precedence.
        if namespace == DeclarationNamespace::TraitMember {
            let destination = if is_wildcard { &mut wildcard } else { &mut explicit };
            for provider in imports.providers(&id) {
                let Some(trait_decl) = declarations.get(provider) else { continue };
                if trait_decl.namespace != DeclarationNamespace::Trait { continue; }
                destination.extend(declarations.ids_in_namespace(
                    &provider.module, DeclarationNamespace::TraitMember, name,
                ).into_iter().filter(|member| declarations.get(member)
                    .is_some_and(|d| d.owner.as_ref() == Some(&trait_decl.symbol))));
            }
        }
        if !is_wildcard && binding.local_name.as_deref() != Some(name) {
            continue;
        }
        let destination = if is_wildcard {
            &mut wildcard
        } else {
            &mut explicit
        };
        for route in imports.routes_named(&id, name) {
            if declarations
                .get(&route.declaration)
                .is_some_and(|d| d.namespace == namespace)
            {
                destination.push(route.declaration.clone());
            }
        }
    }
    if !explicit.is_empty() {
        candidates.extend(explicit);
    } else {
        candidates.extend(wildcard);
    }
    candidates.sort();
    candidates.dedup();
    match candidates.len() {
        0 => ReferenceLookup::NotFound,
        1 => ReferenceLookup::Declaration(candidates.pop().unwrap()),
        _ if matches!(
            namespace,
            DeclarationNamespace::TraitMember | DeclarationNamespace::Starlet
        ) =>
        {
            ReferenceLookup::Overloads(candidates)
        }
        _ => ReferenceLookup::Candidates(candidates),
    }
}

/// Follow module names and aliases in a path, then look up its final name.
pub fn lookup_path(
    declarations: &DeclarationIndex,
    imports: &ImportIndex,
    current_module: &Path,
    path: &Path,
    namespace: DeclarationNamespace,
) -> ReferenceLookup {
    let (mut module, parts) = match path {
        Path::Relative(parts) => (current_module.clone(), parts.as_slice()),
        Path::Absolute(parts) => {
            let Some((root @ PathComponent::Name(_), rest)) = parts.split_first() else {
                return ReferenceLookup::NotFound;
            };
            (Path::Absolute(vec![root.clone()]), rest)
        }
    };
    let Some((PathComponent::Name(name), prefixes)) = parts.split_last() else {
        return ReferenceLookup::NotFound;
    };
    for prefix in prefixes {
        let PathComponent::Name(name) = prefix else {
            return ReferenceLookup::NotFound;
        };
        if let Some(target) = imports.module_alias_target(&module, name) {
            module = target.clone();
        } else if let Some(conflict) = imports.conflicts().iter().find(|conflict| {
            conflict.module == module
                && conflict.local_name == *name
                && conflict.namespace.is_none()
        }) {
            return ReferenceLookup::Conflict(conflict.clone());
        } else {
            return ReferenceLookup::NotFound;
        }
    }
    lookup(declarations, imports, &module, name, namespace)
}

mod lexical;
pub use lexical::{resolve_expression, ResolutionError};

mod types;
pub use types::{NamedTrait, NamedTraitMember, TypeParameters, TypeResolver};

mod items;
pub use items::{ResolvedItem, ResolvedItemBody};
