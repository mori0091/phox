//! Read type information from the declaring module of a resolved provider.
use super::{DeclarationId, DeclarationNamespace, PhoxEngine};
use crate::typesys::{Kind, TypeScheme};

/// Type information available for ordinary imported declarations.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ProviderTypeInfo {
    Scheme(TypeScheme),
    Kind(Kind),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ProviderTypeError {
    UnknownDeclaration(DeclarationId),
    InactiveDeclaration(DeclarationId),
    /// Trait and Starlet candidates require separate handling in E3.
    UnsupportedNamespace(DeclarationNamespace),
    /// The name is indexed, but its type information is not registered yet.
    MissingTypeInfo(DeclarationId),
}

impl PhoxEngine {
    /// Look up an ordinary provider in its defining module's type environment.
    ///
    /// The ID should come from namespace-aware lookup or an import route.
    /// This does not copy bindings into the importing module or instantiate
    /// schemes. Historical IDs cannot safely use the current symbol-keyed
    /// environment after replacement.
    pub fn provider_type_info(
        &self,
        id: &DeclarationId,
    ) -> Result<ProviderTypeInfo, ProviderTypeError> {
        let declaration = self
            .declaration_index
            .get(id)
            .ok_or_else(|| ProviderTypeError::UnknownDeclaration(id.clone()))?;
        match declaration.namespace {
            DeclarationNamespace::Value
            | DeclarationNamespace::ValueConstructor
            | DeclarationNamespace::TypeConstructor => {}
            namespace => return Err(ProviderTypeError::UnsupportedNamespace(namespace)),
        }
        if !self
            .declaration_index
            .ids_in_namespace(
                &declaration.module,
                declaration.namespace,
                &declaration.name,
            )
            .contains(id)
        {
            return Err(ProviderTypeError::InactiveDeclaration(id.clone()));
        }
        let context = self
            .module_infer_ctxs
            .get(&declaration.module)
            .ok_or_else(|| ProviderTypeError::MissingTypeInfo(id.clone()))?;
        let info = match declaration.namespace {
            DeclarationNamespace::TypeConstructor => context
                .get_kind(&declaration.symbol)
                .map(ProviderTypeInfo::Kind),
            _ => context
                .get_type_scheme(&declaration.symbol)
                .map(ProviderTypeInfo::Scheme),
        };
        info.ok_or_else(|| ProviderTypeError::MissingTypeInfo(id.clone()))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::api::parse_items;

    #[test]
    fn indexed_declarations_without_registered_types_are_reported() {
        let mut engine = crate::api::test_engine();
        let module = engine.roots.get("__main__").unwrap();
        let path = module.borrow().path();
        let context = engine.get_infer_ctx(&module);
        let items = parse_items("type PendingBox = PendingWrap; let pending_value = 1;").unwrap();
        // Index only, leaving the module's existing type environment intact.
        engine.declaration_index.index_source_items(&path, &items);
        for (name, namespace) in [
            ("PendingBox", DeclarationNamespace::TypeConstructor),
            ("PendingWrap", DeclarationNamespace::ValueConstructor),
            ("pending_value", DeclarationNamespace::Value),
        ] {
            let ids = engine
                .declaration_index
                .ids_in_namespace(&path, namespace, name);
            assert_eq!(ids.len(), 1);
            let symbol = &engine.declaration_index.get(&ids[0]).unwrap().symbol;
            assert!(context.get_kind(symbol).is_none());
            assert!(context.get_type_scheme(symbol).is_none());
            assert_eq!(
                engine.provider_type_info(&ids[0]),
                Err(ProviderTypeError::MissingTypeInfo(ids[0].clone()))
            );
        }
    }
}
