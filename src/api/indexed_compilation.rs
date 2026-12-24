//! Initial opt-in compiler bridge for ordinary value references.
use super::*;
use crate::reference_resolution::TypeResolver;

fn unsupported(detail: &str) -> Error {
    Error::Message(format!("indexed resolution does not yet support {detail}"))
}

fn reference(symbol: &Symbol) -> Result<(), Error> {
    match symbol {
        Symbol::Unique(_) => Ok(()),
        Symbol::Local(_) => Ok(()),
        Symbol::Method(_) | Symbol::WithCandidates { .. } => {
            Err(unsupported("overload application"))
        }
        Symbol::Unresolved(_) => Err(unsupported("unresolved symbols")),
    }
}

fn pattern(pat: &Pat) -> Result<(), Error> {
    match pat {
        Pat::Var(_) | Pat::Wildcard | Pat::Lit(_) => Ok(()),
        Pat::Con(symbol, args) => {
            reference(symbol)?;
            for arg in args {
                pattern(arg)?;
            }
            Ok(())
        }
        Pat::Tuple(args) | Pat::Array(args, _) => {
            for arg in args {
                pattern(arg)?;
            }
            Ok(())
        }
        Pat::Record(fields) => {
            for (_, pat) in fields {
                pattern(pat)?;
            }
            Ok(())
        }
    }
}

fn expression(expr: &Expr) -> Result<(), Error> {
    if matches!(expr.ty_annotated, Some(TypeAnnotation::Raw(_))) {
        return Err(unsupported("unresolved type annotations"));
    }
    match &expr.body {
        ExprBody::Lit(_) | ExprBody::Builtin(_) => Ok(()),
        ExprBody::Var(symbol) => reference(symbol),
        ExprBody::Con(symbol, args) => {
            reference(symbol)?;
            for arg in args {
                expression(arg)?;
            }
            Ok(())
        }
        ExprBody::Abs(pat, body) => {
            pattern(pat)?;
            expression(body)
        }
        ExprBody::App(a, b) | ExprBody::IndexAccess(a, b) => {
            expression(a)?;
            expression(b)
        }
        ExprBody::If(a, b, c) => {
            expression(a)?;
            expression(b)?;
            expression(c)
        }
        ExprBody::Match(value, arms) => {
            expression(value)?;
            for (pat, body) in arms {
                pattern(pat)?;
                expression(body)?;
            }
            Ok(())
        }
        ExprBody::Array(args) | ExprBody::Tuple(args) => {
            for arg in args {
                expression(arg)?;
            }
            Ok(())
        }
        ExprBody::Record(fields) => {
            for (_, value) in fields {
                expression(value)?;
            }
            Ok(())
        }
        ExprBody::TupleAccess(value, _) | ExprBody::FieldAccess(value, _) => expression(value),
        ExprBody::Block(items) => {
            for item in items {
                match &item.body {
                    ItemBody::Stmt(Stmt::Let(pat, value) | Stmt::LetRec(pat, value)) => {
                        pattern(pat)?;
                        expression(value)?;
                    }
                    ItemBody::Expr(value) => expression(value)?,
                    ItemBody::Decl(_) => return Err(unsupported("block declarations")),
                }
            }
            Ok(())
        }
        ExprBody::RawTraitRecord(_) | ExprBody::TraitRecord(_) => Err(unsupported("trait records")),
    }
}

// The inference environment is keyed by Symbol, so two active ordinary
// declarations sharing that symbol cannot safely be distinguished here.
fn checked_provider<'a>(
    declarations: &'a DeclarationIndex,
    provider: &DeclarationId,
) -> Result<&'a Declaration, Error> {
    let declaration = declarations
        .get(provider)
        .ok_or_else(|| Error::Message(format!("unknown indexed provider: {provider:?}")))?;
    if !matches!(
        declaration.namespace,
        DeclarationNamespace::Value | DeclarationNamespace::ValueConstructor
    ) {
        return Err(unsupported("non-value providers"));
    }
    if !declarations
        .ids_in_namespace(
            &declaration.module,
            declaration.namespace,
            &declaration.name,
        )
        .contains(provider)
    {
        return Err(Error::Message(format!(
            "inactive indexed provider: {provider:?}"
        )));
    }
    let Symbol::Unique(path) = &declaration.symbol else {
        return Err(unsupported("noncanonical providers"));
    };
    let same_symbol = declarations
        .ids_at_path(path)
        .into_iter()
        .filter(|id| {
            declarations.get(id).is_some_and(|d| {
                d.symbol == declaration.symbol
                    && matches!(
                        d.namespace,
                        DeclarationNamespace::Value | DeclarationNamespace::ValueConstructor
                    )
            })
        })
        .count();
    if same_symbol != 1 {
        return Err(Error::Message(format!(
            "ambiguous type environment key: {:?}",
            declaration.symbol
        )));
    }
    Ok(declaration)
}

fn binding_symbols(pat: &Pat) -> Vec<Symbol> {
    let mut symbols = Vec::new();
    pat.visit_bindings(&mut |symbol| symbols.push(symbol.clone()));
    symbols
}

fn register_symbol(engine: &mut PhoxEngine, module: &RefModule, symbol: &Symbol) {
    if let Symbol::Unique(path) = symbol {
        let name = path.last().unwrap().to_string();
        engine.get_symbol_env(module).insert(Path::relative(vec![name]), symbol.clone());
    }
}

impl PhoxEngine {
    pub(super) fn infer_indexed_items(
        &mut self,
        module: &RefModule,
        items: &mut Vec<Item>,
    ) -> Result<Type, Error> {
        let path = module.borrow().path();
        // Track all value declarations in this submission, including destructuring.
        let mut pending = std::collections::HashSet::new();
        let mut bindings = Vec::new();
        for item in items.iter() {
            let mut ids = Vec::new();
            if let ItemBody::Stmt(Stmt::Let(pat, _) | Stmt::LetRec(pat, _)) = &item.body {
                pat.visit_bindings(&mut |symbol| {
                    if let Some(name) = crate::syntax::ast::binding_name(symbol) {
                        ids.extend(self.declaration_index.ids_in_namespace(
                            &path, DeclarationNamespace::Value, name));
                    }
                });
                pending.extend(ids.iter().cloned());
            }
            bindings.push(ids);
        }
        // Starlet names may be overloaded. Match each source occurrence to
        // the corresponding newly indexed occurrence before inference.
        let mut starlet_ids = vec![None; items.len()];
        let mut starlet_counts = std::collections::HashMap::<String, usize>::new();
        for (position, item) in items.iter().enumerate().rev() {
            if let ItemBody::Decl(Decl::RawStarlet(raw)) = &item.body {
                let offset = starlet_counts.entry(raw.name.clone()).or_default();
                let ids = self.declaration_index.ids_in_namespace(
                    &path, DeclarationNamespace::Starlet, &raw.name);
                starlet_ids[position] = Some(ids.iter().rev().nth(*offset).cloned()
                    .ok_or_else(|| Error::Message(format!("missing indexed Starlet: {}", raw.name)))?);
                *offset += 1;
            }
        }
        let mut last = None;
        for ((item, binding_ids), starlet_id) in items.iter_mut().zip(bindings).zip(starlet_ids) {
            // Module and import setup must retain the existing execution order.
            // Their resolver invokes run_items recursively for child modules.
            if matches!(item.body, ItemBody::Decl(Decl::Mod(..) | Decl::Use(_))) {
                self.resolve_item(module, item)?;
                let ty = self.infer_item(module, item)?;
                register_item(self, module, item)?;
                last = Some(ty);
                continue;
            }
            let (mut resolved, providers, named_trait) = {
                let mut resolver = TypeResolver::new(
                    &self.declaration_index, &self.import_index, &path, &mut self.ctx.ty);
                let mut named_trait = None;
                let (resolved, mut providers) = match &item.body {
                    ItemBody::Decl(Decl::RawType(raw)) => {
                        let named = resolver.resolve_type_definition(raw)
                            .map_err(|e| Error::Message(format!("indexed resolution: {e:?}")))?;
                        (Item::decl(Decl::NamedType(named)), Vec::new())
                    }
                    ItemBody::Decl(Decl::Trait(raw)) => {
                        let named = resolver.resolve_trait_definition(raw)
                            .map_err(|e| Error::Message(format!("indexed resolution: {e:?}")))?;
                        named_trait = Some(named);
                        (item.clone(), Vec::new())
                    }
                    ItemBody::Decl(Decl::RawImpl(raw)) => {
                        let mut named = resolver.resolve_impl_with_providers(raw)
                            .map_err(|e| Error::Message(format!("indexed resolution: {e:?}")))?;
                        for (member, expr) in &mut named.members {
                            expression(expr)?;
                            let Symbol::Method(name) = member else { unreachable!() };
                            *member = Symbol::trait_member(name.clone());
                        }
                        (Item::decl(Decl::NamedImpl(named)), Vec::new())
                    }
                    ItemBody::Decl(Decl::RawStarlet(raw)) => {
                        let named = resolver.resolve_starlet_with_providers(raw)
                            .map_err(|e| Error::Message(format!("indexed resolution: {e:?}")))?;
                        expression(&named.expr)?;
                        (Item::decl(Decl::NamedStarlet(named)), Vec::new())
                    }
                    ItemBody::Decl(_) => return Err(unsupported("resolved declarations")),
                    _ => {
                        let (resolved, providers) = resolver
                            .resolve_ordinary_item_with_providers(item)
                            .map_err(|e| Error::Message(format!("indexed resolution: {e:?}")))?;
                        match &resolved.body {
                            ItemBody::Stmt(Stmt::Let(pat, value) | Stmt::LetRec(pat, value)) => {
                                pattern(pat)?;
                                expression(value)?;
                            }
                            ItemBody::Expr(expr) => expression(expr)?,
                            _ => unreachable!(),
                        }
                        (resolved, providers)
                    }
                };
                providers.extend(resolver.take_additional_providers());
                (resolved, providers, named_trait)
            };
            for provider in providers {
                let recursive_self = matches!(&resolved.body, ItemBody::Stmt(Stmt::LetRec(_, _)))
                    && binding_ids.contains(&provider);
                if pending.contains(&provider) && !recursive_self {
                    let declaration = self.declaration_index.get(&provider).unwrap();
                    return Err(Error::UnboundVariable(declaration.symbol.clone()));
                }
                let declaration = self.declaration_index.get(&provider)
                    .ok_or_else(|| Error::Message(format!("unknown indexed provider: {provider:?}")))?;
                if declaration.namespace == DeclarationNamespace::Trait {
                    if !self.declaration_index.ids_in_namespace(&declaration.module, declaration.namespace, &declaration.name).contains(&provider) {
                        return Err(Error::Message(format!("inactive indexed provider: {provider:?}")));
                    }
                    let Symbol::Unique(trait_path) = &declaration.symbol else {
                        return Err(unsupported("noncanonical traits"));
                    };
                    let registered = trait_path.resolve(module, &self.roots)
                        .is_some_and(|(owner, _)| owner.borrow().trait_arities.contains_key(&declaration.name));
                    if !registered {
                        return Err(Error::UnknownTrait(declaration.symbol.clone()));
                    }
                    continue;
                }
                if declaration.namespace == DeclarationNamespace::TypeConstructor {
                    if !self.declaration_index.ids_in_namespace(&declaration.module, declaration.namespace, &declaration.name).contains(&provider) {
                        return Err(Error::Message(format!("inactive indexed provider: {provider:?}")));
                    }
                    if declaration.module == path {
                        // Local type names, including a type's own name, need no transfer.
                        continue;
                    }
                } else {
                    checked_provider(&self.declaration_index, &provider)?;
                }
                if declaration.module != path {
                    let symbol = declaration.symbol.clone();
                    if declaration.namespace == DeclarationNamespace::TypeConstructor {
                        if let Some(kind) = self.indexed_type_kinds.get(&provider).cloned() {
                            self.get_infer_ctx(module).put_kind(symbol, kind);
                            continue;
                        }
                    }
                    match self.provider_type_info(&provider) {
                        Ok(ProviderTypeInfo::Scheme(scheme)) => self.get_infer_ctx(module).put_type_scheme(symbol, scheme),
                        Ok(ProviderTypeInfo::Kind(kind)) => self.get_infer_ctx(module).put_kind(symbol, kind),
                        Err(error) => return Err(Error::Message(format!("indexed provider type: {error:?}"))),
                    }
                }
            }
            if let ItemBody::Decl(Decl::NamedImpl(named)) = &resolved.body {
                if let Some(existing) = self.impl_env.conflicting_head(&named.head, &self.ctx) {
                    return Err(Error::OverlappingImpl { it: named.head.clone(), existing });
                }
            }
            if let Some(named) = named_trait {
                register_symbol(self, module, &named.name);
                crate::resolve::register_named_trait(self, module, &named);
            }
            match &resolved.body {
                ItemBody::Decl(Decl::NamedStarlet(starlet)) => {
                    register_symbol(self, module, &starlet.name);
                }
                ItemBody::Decl(Decl::NamedType(ty)) => {
                    register_symbol(self, module, &ty.name);
                    for variant in &ty.variants { register_symbol(self, module, &variant.name()); }
                }
                ItemBody::Stmt(Stmt::Let(pat, _) | Stmt::LetRec(pat, _)) => {
                    for symbol in binding_symbols(pat) { register_symbol(self, module, &symbol); }
                }
                _ => {}
            }
            let ty = self.infer_item(module, &mut resolved)
                .map_err(|e| Error::Message(format!("infer error: {e}")))?;
            if let Some(id) = starlet_id {
                let ItemBody::Decl(Decl::SchStarlet(scheme)) = &resolved.body else {
                    return Err(Error::Message("missing inferred Starlet".into()));
                };
                let mut candidates = std::mem::take(&mut self.indexed_starlet_candidates);
                let result = candidates.register(self, &id, SchemeTemplate::new(scheme.clone()));
                self.indexed_starlet_candidates = candidates;
                result.map_err(|e| Error::Message(format!("indexed Starlet: {e:?}")))?;
            }
            register_item(self, module, &mut resolved)?;
            for id in binding_ids { pending.remove(&id); }
            *item = resolved;
            last = Some(ty);
        }
        last.ok_or_else(|| Error::Message("program contained no item".into()))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::reference_resolution::ResolutionError;

    #[test]
    fn starlet_templates_follow_declaration_occurrences_across_submissions() {
        let mut engine = PhoxEngine::new();
        let module = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let path = module.borrow().path();
        engine.run_with_indexed_resolution(
            "*let occurrence_e4b = 11; *let occurrence_e4b = true; 0"
        ).unwrap();
        let first = engine.declaration_index.ids_in_namespace(
            &path, DeclarationNamespace::Starlet, "occurrence_e4b");
        assert_eq!(first.len(), 2);
        assert_ne!(first[0], first[1]);

        fn templates(engine: &PhoxEngine, ids: &[DeclarationId]) -> Vec<Scheme<TypedStarlet>> {
            engine.overload_candidates(ids, &engine.indexed_starlet_candidates).unwrap()
                .into_iter().zip(ids).map(|(candidate, expected)| {
                    let OverloadCandidate::Starlet { id, template } = candidate else {
                        panic!("expected Starlet");
                    };
                    assert_eq!(&id, expected);
                    template.scheme_ref().clone()
                }).collect()
        }

        let original = templates(&engine, &first);
        assert_eq!(original[0].target.ty, Type::int());
        assert_eq!(original[1].target.ty, Type::bool_());
        assert!(matches!(original[0].target.expr.body, ExprBody::Lit(Lit::Int(11))));
        assert!(matches!(original[1].target.expr.body, ExprBody::Lit(Lit::Bool(true))));

        engine.run_with_indexed_resolution(r"*let occurrence_e4b = \x. x; 0").unwrap();
        let all = engine.declaration_index.ids_in_namespace(
            &path, DeclarationNamespace::Starlet, "occurrence_e4b");
        assert_eq!(&all[..2], first.as_slice());
        assert_eq!(all.len(), 3);
        let updated = templates(&engine, &all);
        assert_eq!(&updated[..2], original.as_slice());
        assert!(matches!(updated[2].target.expr.body, ExprBody::Abs(..)));
        assert!(matches!(updated[2].target.ty, Type::Fun(..)));
    }

    #[test]
    fn ordinary_lookup_rejects_namespace_collisions_and_patterns_keep_constructor() {
        let module = Path::absolute(vec!["collision"]);
        let mut items = parse_items("type Clash = Clash;").unwrap();
        items.push(Item::stmt(Stmt::Let(
            Pat::Var(Symbol::unresolved("Clash")),
            Box::new(Expr::lit(Lit::Int(1))),
        )));
        let mut declarations = DeclarationIndex::default();
        declarations.index_source_items(&module, &items);
        let imports = ImportIndex::default();
        let mut types = TypeContext::new();
        let mut resolver = TypeResolver::new(&declarations, &imports, &module, &mut types);

        let reference = Item::expr(Expr::expr(ExprBody::Var(Symbol::unresolved("Clash"))));
        assert!(matches!(
            resolver.resolve_ordinary_item_with_providers(&reference),
            Err(ResolutionError::Ambiguous(_, ids)) if ids.len() == 2
        ));

        let pattern = Item::expr(Expr::expr(ExprBody::Abs(
            Pat::Con(Symbol::unresolved("Clash"), vec![]),
            Box::new(Expr::lit(Lit::Int(1))),
        )));
        let (_, providers) = resolver
            .resolve_ordinary_item_with_providers(&pattern)
            .unwrap();
        assert_eq!(providers.len(), 1);
        assert_eq!(
            declarations.get(&providers[0]).unwrap().namespace,
            DeclarationNamespace::ValueConstructor
        );
        assert!(checked_provider(&declarations, &providers[0])
            .unwrap_err()
            .to_string()
            .contains("ambiguous type environment key"));
    }
}
