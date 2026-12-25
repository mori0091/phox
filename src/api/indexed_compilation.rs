//! Initial opt-in compiler bridge for ordinary value references.
use super::*;
use crate::reference_resolution::TypeResolver;
use indexmap::IndexSet;

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) enum IndexedSpecializationKey {
    Overload(StoredOverloadSelection),
    Record(StoredImplSelection),
}

impl IndexedSpecializationKey {
    fn free_vars(&self, ctx: &mut UnifiedContext, vars: &mut IndexSet<Var>) {
        match self {
            Self::Overload(selection) => selection.free_vars(ctx, vars),
            Self::Record(selection) => selection.free_vars(ctx, vars),
        }
    }
}

/// Selections belong to one opt-in compilation, including its child modules.
#[derive(Default)]
pub(super) struct IndexedOverloads {
    next_site: u64,
    selections: HashMap<OverloadSiteId, OverloadSelection>,
    trait_selections: Vec<(TraitHead, StoredImplSelection)>,
    specialized: HashMap<IndexedSpecializationKey, ExprBody>,
    #[cfg(test)]
    cache_hits: Vec<IndexedSpecializationKey>,
    #[cfg(test)]
    inspection: Option<Vec<(OverloadSiteId, Vec<DeclarationId>)>>,
}

impl IndexedOverloads {
    #[cfg(test)]
    pub(super) fn inspect_only(&self) -> bool {
        self.inspection.is_some()
    }
}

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
        ExprBody::Var(Symbol::WithCandidates { .. }) => Ok(()),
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
        ExprBody::TraitRecord(_) => Ok(()),
        ExprBody::RawTraitRecord(_) => Err(unsupported("unresolved trait records")),
    }
}

fn freeze_expression_selections(
    expr: &mut Expr,
    selections: &HashMap<OverloadSiteId, OverloadSelection>,
    trait_selections: &[(TraitHead, StoredImplSelection)],
    ctx: &mut UnifiedContext,
) -> Result<(), Error> {
    if let Some(OverloadState::Pending(site)) = &expr.overload {
        let site = *site;
        if let Some(selection) = selections.get(&site) {
            expr.overload = Some(OverloadState::Selected(selection.store(ctx)));
        } else {
            return Err(Error::Message(format!("missing overload selection at {site:?}")));
        }
    }
    if let (Some(OverloadState::TraitRecord(slot)), ExprBody::TraitRecord(head)) =
        (&mut expr.overload, &expr.body)
    {
        if slot.is_none() {
            let head = head.repr(ctx);
            *slot = trait_selections.iter().find_map(|(candidate, selection)|
                (candidate.repr(ctx) == head).then(|| selection.repr(ctx)));
        }
    }
    match &mut expr.body {
        ExprBody::Abs(_, body) | ExprBody::TupleAccess(body, _) | ExprBody::FieldAccess(body, _) =>
            freeze_expression_selections(body, selections, trait_selections, ctx)?,
        ExprBody::App(a, b) | ExprBody::IndexAccess(a, b) => {
            freeze_expression_selections(a, selections, trait_selections, ctx)?;
            freeze_expression_selections(b, selections, trait_selections, ctx)?;
        }
        ExprBody::If(a, b, c) => {
            freeze_expression_selections(a, selections, trait_selections, ctx)?;
            freeze_expression_selections(b, selections, trait_selections, ctx)?;
            freeze_expression_selections(c, selections, trait_selections, ctx)?;
        }
        ExprBody::Match(value, arms) => {
            freeze_expression_selections(value, selections, trait_selections, ctx)?;
            for (_, body) in arms { freeze_expression_selections(body, selections, trait_selections, ctx)?; }
        }
        ExprBody::Con(_, args) | ExprBody::Array(args) | ExprBody::Tuple(args) => {
            for arg in args { freeze_expression_selections(arg, selections, trait_selections, ctx)?; }
        }
        ExprBody::Record(fields) => {
            for (_, value) in fields { freeze_expression_selections(value, selections, trait_selections, ctx)?; }
        }
        ExprBody::Block(items) => {
            for item in items { freeze_item_selections(item, selections, trait_selections, ctx)?; }
        }
        ExprBody::Lit(_) | ExprBody::Builtin(_) | ExprBody::Var(_)
        | ExprBody::RawTraitRecord(_) | ExprBody::TraitRecord(_) => {}
    }
    Ok(())
}

fn freeze_item_selections(
    item: &mut Item,
    selections: &HashMap<OverloadSiteId, OverloadSelection>,
    trait_selections: &[(TraitHead, StoredImplSelection)],
    ctx: &mut UnifiedContext,
) -> Result<(), Error> {
    match &mut item.body {
        ItemBody::Stmt(Stmt::Let(_, expr) | Stmt::LetRec(_, expr)) =>
            freeze_expression_selections(expr, selections, trait_selections, ctx)?,
        ItemBody::Expr(expr) =>
            freeze_expression_selections(expr, selections, trait_selections, ctx)?,
        // Declarations are finalized when their own schemes are inferred.
        ItemBody::Decl(_) => {}
    }
    Ok(())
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
    pub(crate) fn indexed_cached_body(
        &mut self,
        key: &IndexedSpecializationKey,
        ty: Option<&Type>,
    ) -> Option<ExprBody> {
        let ty = ty?;
        let mut vars = IndexSet::new();
        ty.free_vars(&mut self.ctx, &mut vars);
        key.free_vars(&mut self.ctx, &mut vars);
        if !vars.is_empty() {
            return None;
        }
        let state = self.indexed_overloads.as_mut()?;
        let body = state.specialized.get(key)?.clone();
        #[cfg(test)]
        state.cache_hits.push(key.clone());
        Some(body)
    }

    pub(crate) fn cache_indexed_body(&mut self, key: IndexedSpecializationKey, expr: &Expr) {
        if self.indexed_overloads.is_none() {
            return;
        }
        let mut vars = IndexSet::new();
        key.free_vars(&mut self.ctx, &mut vars);
        expr.free_vars(&mut self.ctx, &mut vars);
        if !vars.is_empty() {
            return;
        }
        let body = expr.repr(&mut self.ctx).body;
        self.indexed_overloads.as_mut().unwrap().specialized.insert(key, body);
    }

    pub(crate) fn record_trait_selection(&mut self, head: TraitHead, implementation: ImplHandle, subst: Subst) {
        if let Some(state) = &mut self.indexed_overloads {
            let mut substitution: Vec<_> = subst.into_iter().collect();
            substitution.sort_by_key(|(var, _)| *var);
            state.trait_selections.push((head, StoredImplSelection {
                implementation, substitution,
            }));
        }
    }

    pub(crate) fn trait_selection(&mut self, head: &TraitHead) -> Option<StoredImplSelection> {
        let head = head.repr(&mut self.ctx);
        self.indexed_overloads.as_ref()?.trait_selections.iter().find_map(|(candidate, selection)| {
            (candidate.repr(&mut self.ctx) == head).then(|| selection.repr(&mut self.ctx))
        })
    }

    pub(crate) fn specialize_indexed_selection(&mut self, selection: &StoredOverloadSelection) -> Expr {
        let subst = selection.repr(&mut self.ctx).substitution();
        if let Some(implementation) = &selection.implementation {
            let declaration = self.declaration_index.get(&selection.declaration)
                .expect("selected trait member must exist");
            let member = Symbol::trait_member(&declaration.name);
            let implementation = implementation.template().scheme_ref().target.apply_subst(&subst)
                .repr(&mut self.ctx);
            implementation.members.into_iter().find(|(name, _, _)| *name == member)
                .expect("selected impl must contain its member").1
        } else {
            let template = self.indexed_starlet_candidates.template(&selection.declaration)
                .expect("selected Starlet must be registered");
            template.scheme_ref().target.apply_subst(&subst).expr.repr(&mut self.ctx)
        }
    }

    pub(crate) fn freeze_overload_expression(&mut self, expr: &mut Expr) -> Result<(), Error> {
        if let Some(state) = &self.indexed_overloads {
            freeze_expression_selections(expr, &state.selections, &state.trait_selections, &mut self.ctx)?;
        }
        Ok(())
    }

    pub(crate) fn freeze_overload_items(&mut self, items: &mut [Item]) -> Result<(), Error> {
        if let Some(state) = &self.indexed_overloads {
            for item in items { freeze_item_selections(item, &state.selections, &state.trait_selections, &mut self.ctx)?; }
        }
        Ok(())
    }

    /// Trial inference may solve nested expressions. Its site IDs and
    /// selections must never enter the main inference run.
    pub(crate) fn with_isolated_overload_selections<T>(
        &mut self, f: impl FnOnce(&mut Self) -> Result<T, Error>,
    ) -> Result<T, Error> {
        if self.indexed_overloads.is_none() { return f(self); }
        let previous = self.indexed_overloads.replace(Default::default());
        let result = f(self);
        self.indexed_overloads = previous;
        result
    }

    /// Metadata errors recorded while compiling Starlets through the legacy
    /// path. They do not interrupt legacy compilation.
    pub fn indexed_starlet_registration_errors(&self) -> &[String] {
        self.indexed_starlet_candidates.registration_errors()
    }

    pub(crate) fn indexed_overloads_active(&self) -> bool {
        self.indexed_overloads.is_some()
    }

    pub(crate) fn allocate_overload_site(&mut self) -> Result<OverloadSiteId, Error> {
        let state = self.indexed_overloads.as_mut()
            .ok_or_else(|| Error::Message("indexed overload outside indexed compilation".into()))?;
        let site = OverloadSiteId(state.next_site);
        state.next_site = state.next_site.checked_add(1)
            .ok_or_else(|| Error::Message("overload site limit reached".into()))?;
        Ok(site)
    }

    pub(crate) fn indexed_overload_constraint(
        &mut self, site: OverloadSiteId, symbol: &Symbol, ty: &Type, ids: &[DeclarationId],
    ) -> Result<Constraint, Error> {
        let candidates = self.overload_candidates(ids, &self.indexed_starlet_candidates)
            .map_err(|e| Error::Message(format!("indexed overload: {e:?}")))?;
        let constraint = OverloadCandidate::resolved_constraint(self, site, symbol, ty, &candidates)
            .map_err(|e| Error::Message(format!("indexed overload: {e:?}")))?;
        #[cfg(test)]
        if let Some(inspection) = self.indexed_overloads.as_mut().and_then(|s| s.inspection.as_mut()) {
            let Constraint::Ty(TypeConstraint::ResolvedOverloaded(_, _, _, schemes, _)) = &constraint else {
                unreachable!()
            };
            inspection.push((site, schemes.iter().map(|candidate| candidate.declaration.clone()).collect()));
        }
        Ok(constraint)
    }

    pub(crate) fn record_overload_selections(&mut self, selections: Vec<OverloadSelection>) -> Result<(), Error> {
        let state = self.indexed_overloads.as_mut()
            .ok_or_else(|| Error::Message("indexed overload outside indexed compilation".into()))?;
        for selection in selections {
            if let Some(previous) = state.selections.get(&selection.site) {
                if previous.declaration != selection.declaration
                    || previous.implementation != selection.implementation
                    || previous.substitution.len() != selection.substitution.len()
                    || previous.substitution.keys().any(|key| !selection.substitution.contains_key(key))
                {
                    return Err(Error::Message(format!("inconsistent overload selection at {:?}", selection.site)));
                }
                // Repeated observations may contain different fresh variables.
                // Reconcile them in the real context after checking compatibility.
                let mut trial = self.ctx.clone();
                for (key, ty) in &previous.substitution {
                    trial.ty.unify(ty, &selection.substitution[key])?;
                }
                for (key, ty) in &previous.substitution {
                    self.ctx.ty.unify(ty, &selection.substitution[key])?;
                }
            } else {
                state.selections.insert(selection.site, selection);
            }
        }
        Ok(())
    }

    // Indexing appends occurrences in source order. Match them before either
    // resolver rewrites the source, including multiple same-name Starlets.
    pub(super) fn source_starlet_ids(&self, module: &RefModule, items: &[Item]) -> Result<Vec<Option<DeclarationId>>, Error> {
        let path = module.borrow().path();
        let mut result = vec![None; items.len()];
        let mut counts = HashMap::<String, usize>::new();
        for (position, item) in items.iter().enumerate().rev() {
            if let ItemBody::Decl(Decl::RawStarlet(raw)) = &item.body {
                let offset = counts.entry(raw.name.clone()).or_default();
                let ids = self.declaration_index.ids_in_namespace(&path, DeclarationNamespace::Starlet, &raw.name);
                result[position] = Some(ids.iter().rev().nth(*offset).cloned()
                    .ok_or_else(|| Error::Message(format!("missing indexed Starlet: {}", raw.name)))?);
                *offset += 1;
            }
        }
        Ok(result)
    }

    pub(super) fn record_starlet_template(&mut self, id: &DeclarationId, item: &Item) -> Result<(), Error> {
        let ItemBody::Decl(Decl::SchStarlet(scheme)) = &item.body else {
            return Err(Error::Message("missing inferred Starlet".into()));
        };
        let mut candidates = std::mem::take(&mut self.indexed_starlet_candidates);
        let result = candidates.register(self, id, SchemeTemplate::new(scheme.clone()));
        self.indexed_starlet_candidates = candidates;
        result.map_err(|e| Error::Message(format!("indexed Starlet: {e:?}")))
    }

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
        let starlet_ids = self.source_starlet_ids(module, items)?;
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
                self.record_starlet_template(&id, &resolved)?;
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
    #[test]
    fn indexed_cache_separates_mptc_heads_and_compilations() {
        let mut engine = PhoxEngine::new();
        engine.indexed_overloads = Some(IndexedOverloads::default());
        engine.indexed_resolution = true;
        engine.run(r#"
            trait CachePairE4d a b {
                same_cache_e4d : a -> Int;
                other_cache_e4d : b -> Int;
            };
            impl CachePairE4d Int Bool {
                same_cache_e4d = \x. 21; other_cache_e4d = \x. 22;
            };
            impl CachePairE4d Int Int {
                same_cache_e4d = \x. 31; other_cache_e4d = \x. 32;
            };
            0
        "#).unwrap();
        let source = r#"{
            let a = @{CachePairE4d Int Bool};
            let b = @{CachePairE4d Int Int};
            let c = @{CachePairE4d Int Bool};
            let d = @{CachePairE4d Int Int};
            (a.same_cache_e4d 0, b.same_cache_e4d 0,
             c.other_cache_e4d true, d.other_cache_e4d 0)
        }"#;
        let (value, _) = engine.run(source).unwrap();
        assert_eq!(value.to_string(), "(21, 31, 22, 32)");
        let mut previous = engine.indexed_overloads.take().unwrap();
        let records: Vec<_> = previous.cache_hits.iter().filter_map(|key| match key {
            IndexedSpecializationKey::Record(selection) => Some(&selection.implementation),
            _ => None,
        }).collect();
        assert!(records.iter().any(|a| records.iter().any(|b| a != b)));
        engine.indexed_resolution = false;

        // Populate the legacy cache, then poison both caches. A fresh indexed
        // run must use neither the previous indexed entries nor legacy entries.
        engine.cache.cache.clear();
        engine.run("@{CachePairE4d Int Bool}").unwrap();
        assert!(!engine.cache.cache.is_empty());
        let legacy = engine.cache.cache.clone();
        for body in engine.cache.cache.values_mut() {
            *body = ExprBody::Lit(Lit::Int(999));
        }
        let poisoned_legacy = engine.cache.cache.clone();
        for body in previous.specialized.values_mut() {
            *body = ExprBody::Lit(Lit::Int(999));
        }
        let previous_entries = previous.specialized.clone();
        engine.indexed_overloads = Some(previous);
        let (value, _) = engine.run_with_indexed_resolution(source).unwrap();
        assert_eq!(value.to_string(), "(21, 31, 22, 32)");
        assert_eq!(engine.cache.cache, poisoned_legacy);
        assert_eq!(engine.indexed_overloads.as_ref().unwrap().specialized, previous_entries);
        engine.indexed_overloads = None;
        let (value, _) = engine.run_with_indexed_resolution(source).unwrap();
        assert_eq!(value.to_string(), "(21, 31, 22, 32)");
        assert!(engine.indexed_overloads.is_none());
        assert_eq!(engine.cache.cache, poisoned_legacy);
        engine.cache.cache = legacy;
    }

    #[test]
    fn indexed_specialization_cache_hits() {
        let mut engine = PhoxEngine::new();
        engine.indexed_overloads = Some(IndexedOverloads::default());
        engine.indexed_resolution = true;
        let (value, _) = engine.run(r#"
            *let cache_id_e4d = \x. x;
            *let cache_outer_e4d = \x. cache_id_e4d x;
            trait CacheRecordE4d a { cache_field_e4d : a -> Int; };
            impl CacheRecordE4d Int { cache_field_e4d = \x. 17; };
            let a = @{CacheRecordE4d Int};
            let b = @{CacheRecordE4d Int};
            (cache_outer_e4d 1, cache_outer_e4d 2,
             cache_outer_e4d true, cache_outer_e4d false,
             a.cache_field_e4d 0, b.cache_field_e4d 0)
        "#).unwrap();
        assert_eq!(value.to_string(), "(1, 2, true, false, 17, 17)");
        let state = engine.indexed_overloads.as_ref().unwrap();
        assert!(state.cache_hits.iter().any(|key| matches!(key, IndexedSpecializationKey::Overload(_))));
        assert!(state.cache_hits.iter().any(|key| matches!(key, IndexedSpecializationKey::Record(_))));

        // A closed key alone must not allow an open result into the cache.
        let key = state.cache_hits[0].clone();
        engine.indexed_overloads.as_mut().unwrap().specialized.remove(&key);
        let var = engine.ctx.ty.fresh_var_id();
        let mut open = Expr::lit(Lit::Int(0));
        open.ty = Some(Type::Var(var));
        engine.cache_indexed_body(key.clone(), &open);
        assert!(!engine.indexed_overloads.as_ref().unwrap().specialized.contains_key(&key));

        // Nor may a closed result be stored under an open substitution.
        let mut open_key = key;
        let selection = match &mut open_key {
            IndexedSpecializationKey::Overload(s) => &mut s.substitution,
            IndexedSpecializationKey::Record(s) => &mut s.substitution,
        };
        selection.push((Var::Ty(var), Type::Var(var)));
        let mut closed = Expr::lit(Lit::Int(0));
        closed.ty = Some(Type::int());
        engine.cache_indexed_body(open_key.clone(), &closed);
        assert!(!engine.indexed_overloads.as_ref().unwrap().specialized.contains_key(&open_key));
    }

    #[test]
    fn definition_time_record_evidence_is_specialized_per_instance() {
        let mut engine = PhoxEngine::new();
        engine.run_with_indexed_resolution(r#"
            *let record_id_e4d = \x. x;
            trait SavedRecordE4d a { saved_field_e4d : a -> Int; };
            impl SavedRecordE4d (Option a) {
                saved_field_e4d = \x. { let y = record_id_e4d x; 10 };
            };
            *let saved_record_e4d = \x. { let y = (x) : a; @{SavedRecordE4d (Option a)} };
            0
        "#).unwrap();
        let root = Path::absolute(vec!["__main__"]);
        let id = engine.declaration_index.ids_in_namespace(
            &root, DeclarationNamespace::Starlet, "saved_record_e4d"
        ).pop().unwrap();
        let scheme = engine.indexed_starlet_candidates.template(&id).unwrap().scheme_ref().clone();
        for ty in [Type::int(), Type::bool_()] {
            let (_, instance) = scheme.instantiate(&mut engine.ctx);
            let Type::Fun(arg, _) = instance.ty else { panic!("expected function") };
            engine.ctx.ty.unify(&arg, &ty).unwrap();
            let instance = instance.expr.repr(&mut engine.ctx);
            let ExprBody::Abs(_, body) = instance.body else { panic!("expected lambda") };
            let ExprBody::Block(items) = body.body else { panic!("expected block") };
            let ItemBody::Expr(record) = &items.last().unwrap().body else { panic!("expected record") };
            let Some(OverloadState::TraitRecord(Some(selection))) = &record.overload else {
                panic!("definition-time evidence missing");
            };
            assert!(selection.substitution.iter().any(|(_, value)| *value == ty));
            let subst = selection.substitution.iter().cloned().collect();
            let implementation = selection.implementation.template().scheme_ref().target
                .apply_subst(&subst).repr(&mut engine.ctx);
            let mut selections = Vec::new();
            saved_selections(&implementation.members[0].1, &mut selections);
            assert!(selections.iter().any(|s| s.substitution.iter().any(|(_, value)|
                *value == implementation.head.params[0])));
        }
    }

    #[test]
    fn probe_e4d3_requires_chain() {
        use super::*;
        let mut engine = PhoxEngine::new();
        engine.run(r#"
            trait ProbeNeed a { probe_need : a -> Bool; };
            impl ProbeNeed (Option a) {
                probe_need = \x. @{Eq (Option a)}.(==) x x;
            };
            trait ProbeWrap a { probe_wrap : a -> Bool; };
            0
        "#).unwrap();
        engine.run(r#"
            *let legacy_inner_probe = \x. probe_need x;
            *let legacy_outer_probe = \x. legacy_inner_probe x;
            trait LegacyWrapProbe a { legacy_wrap_probe : a -> Bool; };
            impl LegacyWrapProbe (Option a) { legacy_wrap_probe = \x. legacy_outer_probe x; };
            0
        "#).unwrap();
        let source = r#"
            *let probe_inner = \x. probe_need x;
            *let probe_outer = \x. probe_inner x;
            impl ProbeWrap (Option a) { probe_wrap = \x. probe_outer x; };
            0
        "#;
        let (result, _) = inspect_indexed(&mut engine, source);
        result.unwrap();
        let root = Path::absolute(vec!["__main__"]);
        for name in ["legacy_inner_probe", "legacy_outer_probe", "probe_inner", "probe_outer"] {
            let id = engine.declaration_index.ids_in_namespace(&root, DeclarationNamespace::Starlet, name).pop().unwrap();
            assert!(!engine.indexed_starlet_candidates.template(&id).unwrap().scheme_ref().constraints.requires.is_empty(), "{name}");
        }
        let legacy_good = engine.run("(legacy_outer_probe (Some 1), legacy_wrap_probe (Some 1))");
        assert!(legacy_good.is_ok(), "{legacy_good:?}");
        let (result, _) = inspect_indexed(&mut engine, "(probe_outer (Some 1), probe_wrap (Some 1))");
        result.unwrap();
        let (legacy_value, legacy_type) = engine.run(
            "(legacy_outer_probe (Some 1), legacy_wrap_probe (Some 1))"
        ).unwrap();
        let (indexed_value, indexed_type) = engine.run_with_indexed_resolution(
            "(probe_outer (Some 1), probe_wrap (Some 1))"
        ).unwrap();
        assert_eq!(indexed_type.to_string(), legacy_type.to_string());
        assert_eq!(indexed_value.to_string(), legacy_value.to_string());
        assert_eq!(indexed_value.to_string(), "(true, true)");
        let legacy_bad = engine.run("legacy_outer_probe (Some (\\x. x))");
        assert!(matches!(legacy_bad, Err(Error::MissingImpl(_))), "{legacy_bad:?}");
        let (bad, _) = inspect_indexed(&mut engine, "probe_outer (Some (\\x. x))");
        assert!(matches!(bad, Err(Error::MissingImpl(_))), "{bad:?}");
        let legacy_bad_impl = engine.run("legacy_wrap_probe (Some (\\x. x))");
        assert!(matches!(legacy_bad_impl, Err(Error::MissingImpl(_))), "{legacy_bad_impl:?}");
        let (bad_impl, _) = inspect_indexed(&mut engine, "probe_wrap (Some (\\x. x))");
        assert!(matches!(bad_impl, Err(Error::MissingImpl(_))), "{bad_impl:?}");
    }
    use super::*;
    use crate::reference_resolution::ResolutionError;

    fn assert_starlet_registry(engine: &PhoxEngine) {
        assert!(engine.indexed_starlet_candidates.registration_errors().is_empty(),
            "{:?}", engine.indexed_starlet_candidates.registration_errors());
        let mut registered = Vec::new();
        for path in engine.roots.module_paths() {
            for (occurrence, declaration) in engine.declaration_index.declarations_in(&path).iter().enumerate() {
                if declaration.namespace != DeclarationNamespace::Starlet {
                    continue;
                }
                let id = DeclarationId { module: path.clone(), occurrence };
                if !engine.declaration_index.ids_in_namespace(&path, declaration.namespace, &declaration.name).contains(&id) {
                    continue;
                }
                let template = engine.indexed_starlet_candidates.template(&id)
                    .unwrap_or_else(|| panic!("missing template for {id:?}"));
                assert_eq!(template.scheme_ref().target.name, declaration.symbol);
                assert!(engine.starlet_env.get_by_name(&declaration.symbol).contains(template),
                    "template not in legacy environment: {id:?}");
                assert!(!registered.contains(template), "reused template for {id:?}");
                registered.push(template.clone());
            }
        }
        for template in engine.starlet_env.iter() {
            assert!(registered.contains(template), "unindexed legacy template: {:?}", template.scheme_ref().target.name);
        }
    }

    #[test]
    fn legacy_starlets_are_indexed_at_boot_and_on_later_submissions() {
        let mut engine = PhoxEngine::new();
        assert_starlet_registry(&engine);
        engine.run(r"*let legacy_choice_e4c = \x. (x) : Int; *let legacy_choice_e4c = \x. (x) : Bool; 0").unwrap();
        let root = Path::absolute(vec!["__main__"]);
        let first = engine.declaration_index.ids_in_namespace(&root, DeclarationNamespace::Starlet, "legacy_choice_e4c");
        assert_eq!(first.len(), 2);
        let template = |engine: &PhoxEngine, id: &DeclarationId| {
            engine.indexed_starlet_candidates.template(id).unwrap().scheme_ref().target.ty.clone()
        };
        assert_eq!(template(&engine, &first[0]), Type::fun(Type::int(), Type::int()));
        assert_eq!(template(&engine, &first[1]), Type::fun(Type::bool_(), Type::bool_()));
        engine.run(r"*let legacy_choice_e4c = \x. (x) : (); 0").unwrap();
        let all = engine.declaration_index.ids_in_namespace(&root, DeclarationNamespace::Starlet, "legacy_choice_e4c");
        assert_eq!(&all[..2], first.as_slice());
        assert_eq!(template(&engine, &all[2]), Type::fun(Type::unit(), Type::unit()));
        assert_starlet_registry(&engine);
    }

    // Run the real indexed resolver, inference and solver. Skip application
    // and VM execution while inspecting the solver's inputs and selections.
    fn inspect_indexed(engine: &mut PhoxEngine, src: &str) -> (Result<(), Error>, IndexedOverloads) {
        let previous = engine.indexed_resolution;
        let old = engine.indexed_overloads.replace(IndexedOverloads {
            inspection: Some(Vec::new()),
            ..Default::default()
        });
        engine.indexed_resolution = true;
        let result = engine.run(src).map(|_| ());
        let state = engine.indexed_overloads.take().unwrap();
        engine.indexed_overloads = old;
        engine.indexed_resolution = previous;
        (result, state)
    }

    fn saved_selections<'a>(expr: &'a Expr, out: &mut Vec<&'a StoredOverloadSelection>) {
        assert!(!matches!(expr.overload, Some(OverloadState::Pending(_))), "stored template retained a site");
        if let Some(OverloadState::Selected(selection)) = &expr.overload { out.push(selection); }
        match &expr.body {
            ExprBody::Abs(_, body) | ExprBody::TupleAccess(body, _) | ExprBody::FieldAccess(body, _) =>
                saved_selections(body, out),
            ExprBody::App(a, b) | ExprBody::IndexAccess(a, b) => {
                saved_selections(a, out);
                saved_selections(b, out);
            }
            ExprBody::If(a, b, c) => {
                saved_selections(a, out);
                saved_selections(b, out);
                saved_selections(c, out);
            }
            ExprBody::Match(value, arms) => {
                saved_selections(value, out);
                for (_, body) in arms { saved_selections(body, out); }
            }
            ExprBody::Con(_, args) | ExprBody::Array(args) | ExprBody::Tuple(args) => {
                for arg in args { saved_selections(arg, out); }
            }
            ExprBody::Record(fields) => {
                for (_, value) in fields { saved_selections(value, out); }
            }
            ExprBody::Block(items) => {
                for item in items {
                    match &item.body {
                        ItemBody::Stmt(Stmt::Let(_, value) | Stmt::LetRec(_, value)) =>
                            saved_selections(value, out),
                        ItemBody::Expr(value) => saved_selections(value, out),
                        ItemBody::Decl(_) => {}
                    }
                }
            }
            _ => {}
        }
    }

    #[test]
    fn indexed_templates_keep_independent_selections_across_submissions() {
        let mut engine = PhoxEngine::new();
        engine.run(r#"
            *let base_e4d2 = \x. x;
            trait BaseE4d2 a { base_member_e4d2 : a -> Int; };
            impl BaseE4d2 a { base_member_e4d2 = \x. 10; };
            trait UseE4d2 a { use_member_e4d2 : a -> Int; };
            0
        "#).unwrap();
        let (result, state) = inspect_indexed(&mut engine, r#"
            *let outer_e4d2 = \x. base_e4d2 x;
            *let via_trait_e4d2 = \x. base_member_e4d2 x;
            impl UseE4d2 Int {
                use_member_e4d2 = {
                    let ignored = base_e4d2 true;
                    \x. base_member_e4d2 (base_e4d2 x)
                };
            };
            0
        "#);
        result.unwrap();
        // The impl's trial inference also solves the inner let. Its sites
        // must not appear in the main inference table.
        assert_eq!(state.next_site, 5);
        assert_eq!(state.selections.len(), 5);
        let root = Path::absolute(vec!["__main__"]);
        let id = |engine: &PhoxEngine, ns, name| {
            engine.declaration_index.ids_in_namespace(&root, ns, name).pop().unwrap()
        };
        let base = id(&engine, DeclarationNamespace::Starlet, "base_e4d2");
        let member = id(&engine, DeclarationNamespace::TraitMember, "base_member_e4d2");
        let outer = id(&engine, DeclarationNamespace::Starlet, "outer_e4d2");
        let via = id(&engine, DeclarationNamespace::Starlet, "via_trait_e4d2");
        let outer_scheme = engine.indexed_starlet_candidates.template(&outer).unwrap().scheme_ref().clone();
        let mut selections = Vec::new();
        saved_selections(&outer_scheme.target.expr, &mut selections);
        assert_eq!(selections.len(), 1);
        assert_eq!(selections[0].declaration, base);
        assert!(selections[0].implementation.is_none());
        let via_scheme = engine.indexed_starlet_candidates.template(&via).unwrap().scheme_ref();
        selections.clear();
        saved_selections(&via_scheme.target.expr, &mut selections);
        assert_eq!(selections.len(), 1);
        assert_eq!(selections[0].declaration, member);
        assert!(selections[0].implementation.is_some());

        let owner = Symbol::Unique(root.concat_str(&["UseE4d2"]));
        let implementation = engine.impl_env.handles_by_name(&owner).pop().unwrap();
        let mut selections = Vec::new();
        for (_, expr, _) in &implementation.template().scheme_ref().target.members {
            saved_selections(expr, &mut selections);
        }
        assert!(selections.iter().any(|s| s.declaration == base));
        assert!(selections.iter().any(|s| s.declaration == member && s.implementation.is_some()));

        // Instantiate the complete stored scheme twice. The substitution's
        // domain stays in the selected template's scope, while its range is fresh.
        let (_, _, first) = outer_scheme.instantiate_with_subst(&mut engine.ctx);
        let (_, _, second) = outer_scheme.instantiate_with_subst(&mut engine.ctx);
        engine.ctx.ty.unify(&first.ty, &Type::fun(Type::int(), Type::int())).unwrap();
        engine.ctx.ty.unify(&second.ty, &Type::fun(Type::bool_(), Type::bool_())).unwrap();
        let first = first.repr(&mut engine.ctx);
        let second = second.repr(&mut engine.ctx);
        let mut a = Vec::new();
        let mut b = Vec::new();
        saved_selections(&first.expr, &mut a);
        saved_selections(&second.expr, &mut b);
        assert_eq!(a[0].substitution.len(), b[0].substitution.len());
        assert!(a[0].substitution.iter().zip(&b[0].substitution)
            .any(|((ka, va), (kb, vb))| ka == kb && va != vb));
        assert_eq!(outer_scheme.target.ty.repr(&mut engine.ctx),
            outer_scheme.target.ty, "stored scheme was contaminated");

        let (result, state) = inspect_indexed(&mut engine, r#"
            *let later_e4d2 = \x. outer_e4d2 x;
            (outer_e4d2 1, outer_e4d2 true)
        "#);
        result.unwrap();
        let mut instances: Vec<_> = state.selections.values()
            .filter(|s| s.declaration == outer)
            .map(|s| s.resolved_substitution(&mut engine.ctx))
            .collect();
        assert_eq!(instances.len(), 3);
        instances.retain(|s| !s.is_empty());
        assert!(instances.len() >= 2);
        assert!(instances.iter().any(|s| s.values().any(|t| *t == Type::int())));
        assert!(instances.iter().any(|s| s.values().any(|t| *t == Type::bool_())));
        let later = id(&engine, DeclarationNamespace::Starlet, "later_e4d2");
        let later_scheme = engine.indexed_starlet_candidates.template(&later).unwrap().scheme_ref();
        let mut selections = Vec::new();
        saved_selections(&later_scheme.target.expr, &mut selections);
        assert_eq!(selections[0].declaration, outer);
    }

    #[test]
    fn indexed_solver_tracks_restricted_candidates_across_modules() {
        let mut engine = PhoxEngine::new();
        engine.run(r#"
            trait E4cInt a { e4c_member : a -> Int; };
            trait E4cBool a { e4c_member : a -> Int; };
            impl E4cInt Int { e4c_member = \x. 11; };
            impl E4cBool Bool { e4c_member = \x. 22; };
            *let e4c_choice = \x. (x) : Int;
            *let e4c_choice = \x. (x) : Bool;
            mod limited_e4c {
                trait E4cOther a { e4c_member : a -> Int; };
                impl E4cOther Bool { e4c_member = \x. 33; };
                *let e4c_choice = \x. (x) : ();
            };
            0
        "#).unwrap();
        let root = Path::absolute(vec!["__main__"]);
        let members = engine.declaration_index.ids_in_namespace(&root, DeclarationNamespace::TraitMember, "e4c_member");
        let choices = engine.declaration_index.ids_in_namespace(&root, DeclarationNamespace::Starlet, "e4c_choice");
        let limited = root.concat_str(&["limited_e4c"]);
        let limited_member = engine.declaration_index.ids_in_namespace(&limited, DeclarationNamespace::TraitMember, "e4c_member");
        let limited_choice = engine.declaration_index.ids_in_namespace(&limited, DeclarationNamespace::Starlet, "e4c_choice");
        let (result, state) = inspect_indexed(&mut engine, r#"
            let a_e4c = e4c_choice 1;
            mod child_e4c { let b = ::__main__::e4c_choice true; };
            (e4c_member 1, e4c_member true, a_e4c,
             ::__main__::limited_e4c::e4c_member true,
             ::__main__::limited_e4c::e4c_choice ())
        "#);
        result.unwrap();
        let observed = state.inspection.as_ref().unwrap();
        assert_eq!(observed.len(), 6);
        assert_eq!(state.selections.len(), 6);
        let selected = |site: &OverloadSiteId| state.selections.get(site).map(|s| &s.declaration);
        assert!(observed.iter().any(|(site, ids)| ids == &choices && selected(site) == Some(&choices[0])));
        assert!(observed.iter().any(|(site, ids)| ids == &choices && selected(site) == Some(&choices[1])));
        assert!(observed.iter().any(|(site, ids)| ids == &members && selected(site) == Some(&members[0])));
        assert!(observed.iter().any(|(site, ids)| ids == &members && selected(site) == Some(&members[1])));
        for expected in [&limited_member, &limited_choice] {
            assert_eq!(expected.len(), 1);
            assert!(observed.iter().any(|(site, ids)| ids == expected && selected(site) == expected.first()));
        }
        let sites: std::collections::HashSet<_> = observed.iter().map(|(site, _)| *site).collect();
        assert_eq!(sites.len(), observed.len());
    }

    #[test]
    fn indexed_solver_reports_ambiguity_mismatch_and_generalization() {
        let mut engine = PhoxEngine::new();
        engine.run(r"*let e4c_amb = \x. x; *let e4c_amb = \x. (x) : Int; *let e4c_only_int = \x. (x) : Int; 0").unwrap();
        let (ambiguous, state) = inspect_indexed(&mut engine, "e4c_amb 1");
        assert!(ambiguous.is_err());
        assert!(state.selections.is_empty());
        let (missing, state) = inspect_indexed(&mut engine, "e4c_only_int true");
        assert!(missing.is_err());
        assert!(state.selections.is_empty());
        let (generalized, state) = inspect_indexed(&mut engine, r"let e4c_f = \x. e4c_amb x; 0");
        assert!(generalized.is_err());
        assert!(state.selections.is_empty());
        let (recursive, _) = inspect_indexed(&mut engine, r"let rec e4c_f = \x. e4c_amb x; 0");
        assert!(recursive.is_err());
        let (starlet, _) = inspect_indexed(&mut engine, r"*let e4c_f = \x. e4c_amb x; 0");
        assert!(starlet.is_err());
    }

    #[test]
    fn ordinary_let_and_let_rec_propagate_overload_residuals() {
        let mut engine = PhoxEngine::new();
        engine.run(r#"
            *let pick_e4d2 = \x. (x) : Int;
            *let pick_e4d2 = \x. (x) : Bool;
            0
        "#).unwrap();
        let root = Path::absolute(vec!["__main__"]);
        let ids = engine.declaration_index.ids_in_namespace(&root, DeclarationNamespace::Starlet, "pick_e4d2");
        assert_eq!(ids.len(), 2);
        for binding in ["let", "let rec"] {
            // The inner binding cannot select an overload. The annotation
            // outside that binding constrains its result to Int.
            let source = format!(r"(\x. {{ {binding} y = pick_e4d2 x; (y) : Int }}) 1");
            let legacy = engine.run(&source).unwrap();
            assert_eq!(legacy.0.to_string(), "1");
            let (result, state) = inspect_indexed(&mut engine, &source);
            result.unwrap();
            assert_eq!(state.selections.len(), 1);
            assert_eq!(state.selections.values().next().unwrap().declaration, ids[0]);

            let unresolved = format!(r"\x. {{ {binding} y = pick_e4d2 x; y }}");
            let legacy = engine.run(&unresolved).unwrap_err().to_string();
            let (indexed, state) = inspect_indexed(&mut engine, &unresolved);
            let indexed = indexed.unwrap_err().to_string();
            for error in [&legacy, &indexed] {
                assert!(error.contains("ambiguous variable") && error.contains("pick_e4d2"),
                    "{binding}: {error}");
            }
            assert!(state.selections.is_empty());
        }
    }

    #[test]
    fn indexed_failure_restores_mode_and_legacy_compilation() {
        let mut engine = PhoxEngine::new();
        engine.run(r"*let e4c_only = \x. (x) : Int; 0").unwrap();
        assert!(engine.run_with_indexed_resolution("type E4cTemporary = E4cTemporary; e4c_only true").is_err());
        assert!(!engine.indexed_resolution);
        assert!(engine.indexed_overloads.is_none());
        assert!(engine.indexed_type_kinds.is_empty());
        assert_eq!(engine.run("e4c_only 7").unwrap().0.to_string(), "7");

        // A parent site must not stop a child with no overloads.
        let (value, _) = engine.run_with_indexed_resolution(
            "e4c_only 7; mod plain_e4c { let x = 1; }; 0"
        ).unwrap();
        assert_eq!(value.to_string(), "0");
        let child = Path::absolute(vec!["__main__", "plain_e4c"]);
        let ids = engine.declaration_index.ids_in_namespace(&child, DeclarationNamespace::Value, "x");
        assert_eq!(ids.len(), 1);
        assert!(engine.provider_type_info(&ids[0]).is_ok());
        // The child installed its global.
        assert_eq!(engine.run("plain_e4c::x").unwrap().0.to_string(), "1");

        let (value, _) = engine.run_with_indexed_resolution(
            "mod overloaded_e4c { let x = ::__main__::e4c_only 7; }; 0"
        ).unwrap();
        assert_eq!(value.to_string(), "0");
        assert_eq!(engine.run("overloaded_e4c::x").unwrap().0.to_string(), "7");
        assert!(!engine.indexed_resolution);
        assert!(engine.indexed_overloads.is_none());
        assert_eq!(engine.run("e4c_only 8").unwrap().0.to_string(), "8");

        // Re-observing one site may use fresh variables that have since
        // been unified. Preserve the selected identity and reconcile them.
        let root = Path::absolute(vec!["__main__"]);
        let declaration = engine.declaration_index.ids_in_namespace(
            &root, DeclarationNamespace::Starlet, "e4c_only"
        ).pop().unwrap();
        let original = engine.ctx.ty.fresh_var_id();
        let first = engine.ctx.ty.fresh_var_id();
        let second = engine.ctx.ty.fresh_var_id();
        let selection = |variable| OverloadSelection {
            site: OverloadSiteId(900),
            declaration: declaration.clone(),
            implementation: None,
            substitution: [(Var::Ty(original), Type::Var(variable))].into_iter().collect(),
        };
        engine.indexed_overloads = Some(Default::default());
        engine.record_overload_selections(vec![selection(first)]).unwrap();
        engine.ctx.ty.unify(&Type::Var(first), &Type::int()).unwrap();
        engine.record_overload_selections(vec![selection(second)]).unwrap();
        assert_eq!(Type::Var(second).repr(&mut engine.ctx), Type::int());

        let template = engine.impl_env.iter().next().unwrap().clone();
        let owner = template.scheme_ref().target.head.name.clone();
        let handle = engine.impl_env.handles_by_name(&owner).remove(0);
        let mut other = ImplEnv::new();
        assert!(other.insert(template));
        let other_handle = other.handles_by_name(&owner).remove(0);
        let mut selected = selection(first);
        selected.implementation = Some(handle);
        selected.site = OverloadSiteId(901);
        engine.record_overload_selections(vec![selected.clone()]).unwrap();
        selected.implementation = Some(other_handle);
        assert!(engine.record_overload_selections(vec![selected]).is_err());
        engine.indexed_overloads = None;
    }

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
