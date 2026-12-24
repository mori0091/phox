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
    if expr.ty_annotated.is_some() {
        return Err(unsupported("type annotations"));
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

impl PhoxEngine {
    pub(super) fn infer_indexed_items(
        &mut self,
        module: &RefModule,
        items: &mut Vec<Item>,
    ) -> Result<Type, Error> {
        let path = module.borrow().path();
        if items
            .iter()
            .any(|item| matches!(item.body, ItemBody::Decl(_)))
        {
            return Err(unsupported("declarations"));
        }
        // Resolve and validate the whole input before changing the inference environment.
        let mut resolver = TypeResolver::new(
            &self.declaration_index,
            &self.import_index,
            &path,
            &mut self.ctx.ty,
        );
        let mut prepared = Vec::new();
        for item in items.iter() {
            let (item, providers) = resolver
                .resolve_ordinary_item_with_providers(item)
                .map_err(|e| Error::Message(format!("indexed resolution: {e:?}")))?;
            match &item.body {
                ItemBody::Stmt(Stmt::Let(pat, value) | Stmt::LetRec(pat, value)) => {
                    if !matches!(pat, Pat::Var(Symbol::Unique(_))) {
                        return Err(unsupported("top-level destructuring"));
                    }
                    expression(value)?;
                }
                ItemBody::Expr(expr) => expression(expr)?,
                ItemBody::Decl(_) => return Err(unsupported("declarations")),
            }
            prepared.push((item, providers));
        }

        // The index includes later declarations. Their type schemes are not
        // available to ordinary initializers, even if an older REPL binding
        // happens to have the same canonical symbol.
        let mut pending = std::collections::HashSet::new();
        let mut bindings = Vec::new();
        for (item, _) in &prepared {
            let binding = match &item.body {
                ItemBody::Stmt(
                    Stmt::Let(Pat::Var(Symbol::Unique(p)), _)
                    | Stmt::LetRec(Pat::Var(Symbol::Unique(p)), _),
                ) => {
                    let name = p.last().unwrap().to_string();
                    let ids = self.declaration_index.ids_in_namespace(
                        &path,
                        DeclarationNamespace::Value,
                        &name,
                    );
                    if ids.len() != 1 {
                        return Err(Error::Message(format!("ambiguous indexed binding: {name}")));
                    }
                    pending.insert(ids[0].clone());
                    Some(ids[0].clone())
                }
                _ => None,
            };
            bindings.push(binding);
        }

        let mut last = None;
        items.clear();
        for ((mut item, refs), binding) in prepared.into_iter().zip(bindings) {
            for provider in refs {
                let recursive_self = matches!(&item.body, ItemBody::Stmt(Stmt::LetRec(_, _)))
                    && binding.as_ref() == Some(&provider);
                if pending.contains(&provider) && !recursive_self {
                    let declaration = self.declaration_index.get(&provider).unwrap();
                    return Err(Error::UnboundVariable(declaration.symbol.clone()));
                }
                let declaration = checked_provider(&self.declaration_index, &provider)?;
                if declaration.module != path {
                    let symbol = declaration.symbol.clone();
                    match self.provider_type_info(&provider) {
                        Ok(ProviderTypeInfo::Scheme(scheme)) => {
                            self.get_infer_ctx(module).put_type_scheme(symbol, scheme)
                        }
                        Ok(ProviderTypeInfo::Kind(_)) => unreachable!(),
                        Err(error) => {
                            return Err(Error::Message(format!("indexed provider type: {error:?}")))
                        }
                    }
                }
            }
            if let ItemBody::Stmt(
                Stmt::Let(Pat::Var(symbol), _) | Stmt::LetRec(Pat::Var(symbol), _),
            ) = &item.body
            {
                let Symbol::Unique(p) = symbol else {
                    unreachable!()
                };
                let name = p.last().unwrap().to_string();
                self.get_symbol_env(module)
                    .insert(Path::relative(vec![name]), symbol.clone());
            }
            let ty = self
                .infer_item(module, &mut item)
                .map_err(|e| Error::Message(format!("infer error: {e}")))?;
            register_item(self, module, &mut item)?;
            if let Some(binding) = binding {
                pending.remove(&binding);
            }
            last = Some(ty);
            items.push(item);
        }
        last.ok_or_else(|| Error::Message("program contained no item".into()))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::reference_resolution::ResolutionError;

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
