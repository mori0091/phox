use std::collections::{HashMap, HashSet};

use super::{
    collect_declared_modules, resolve_module_prefix, Decl, DeclarationId, DeclarationIndex,
    DeclarationNamespace, Error, ImportBinding, ImportConflict, ImportIndex, ImportIssue,
    ImportIssueKind, ImportRoute, ImportTarget, Item, ItemBody, ModuleImportRoute, Path,
    PathComponent, RetiredBinding,
};

#[derive(Clone, Debug, Default)]
pub(super) struct Resolution {
    routes: Vec<ImportRoute>,
    usable_len: usize,
    blocked: HashSet<DeclarationNamespace>,
    cycle: bool,
}

impl Resolution {
    pub(super) fn usable_routes(&self) -> &[ImportRoute] {
        &self.routes[..self.usable_len]
    }
}

struct Resolver<'a> {
    imports: &'a ImportIndex,
    previous: &'a ImportIndex,
    declarations: &'a DeclarationIndex,
    memo: HashMap<(Path, String), Resolution>,
}

// Module names occupy their own namespace. Follow their import bindings using
// the same snapshot rules as declaration bindings.
struct ModuleResolver<'a> {
    imports: &'a ImportIndex,
    previous: &'a ImportIndex,
    modules: &'a [Path],
    memo: HashMap<(Path, String), Vec<ModuleImportRoute>>,
}

impl ModuleResolver<'_> {
    fn reachable_target(&self, path: &Path, visited: &mut HashSet<(Path, String)>) -> bool {
        let Path::Absolute(parts) = path else {
            return false;
        };
        let Some((name, parent)) = parts.split_last() else {
            return false;
        };
        self.reachable_name(&Path::Absolute(parent.to_vec()), &name.to_string(), visited)
    }

    fn reachable_name(
        &self,
        module: &Path,
        name: &str,
        visited: &mut HashSet<(Path, String)>,
    ) -> bool {
        if !visited.insert((module.clone(), name.to_string())) {
            return false;
        }
        if self
            .modules
            .contains(&module.concat(&[PathComponent::Name(name.to_string())]))
        {
            return true;
        }
        for (occurrence, binding) in self.imports.bindings_in(module).iter().enumerate() {
            let id = self.imports.binding_id(module, occurrence).unwrap();
            if self.previous.binding_id(module, occurrence).as_ref() == Some(&id) {
                if !self.previous.module_routes_named(&id, name).is_empty() {
                    return true;
                }
                continue;
            }
            match &binding.target {
                ImportTarget::Module(_) if binding.local_name.as_deref() == Some(name) => {
                    return true
                }
                ImportTarget::Declaration { path, .. }
                    if binding.local_name.as_deref() == Some(name) =>
                {
                    if self.reachable_target(path, visited) {
                        return true;
                    }
                }
                ImportTarget::Wildcard(provider) => {
                    if self.reachable_name(provider, name, visited) {
                        return true;
                    }
                }
                _ => {}
            }
        }
        false
    }

    fn target(
        &mut self,
        path: &Path,
        visiting: &mut HashSet<(Path, String)>,
    ) -> Vec<ModuleImportRoute> {
        let Path::Absolute(parts) = path else {
            return Vec::new();
        };
        let Some((name, parent)) = parts.split_last() else {
            return Vec::new();
        };
        self.name(
            &Path::Absolute(parent.to_vec()),
            &name.to_string(),
            visiting,
        )
    }

    fn name(
        &mut self,
        module: &Path,
        name: &str,
        visiting: &mut HashSet<(Path, String)>,
    ) -> Vec<ModuleImportRoute> {
        let key = (module.clone(), name.to_string());
        if visiting.contains(&key) {
            return Vec::new();
        }
        let top_level = visiting.is_empty();
        if top_level {
            if let Some(routes) = self.memo.get(&key) {
                return routes.clone();
            }
        }
        visiting.insert(key.clone());
        let child = module.concat(&[PathComponent::Name(name.to_string())]);
        let mut routes = Vec::new();
        if self.modules.contains(&child) {
            routes.push(ModuleImportRoute {
                module: child,
                bindings: Vec::new(),
            });
        }
        let mut wildcards = Vec::new();
        for (occurrence, binding) in self.imports.bindings_in(module).iter().enumerate() {
            let id = self.imports.binding_id(module, occurrence).unwrap();
            let wildcard = matches!(binding.target, ImportTarget::Wildcard(_));
            if !wildcard && binding.local_name.as_deref() != Some(name) {
                continue;
            }
            let frozen = self.previous.binding_id(module, occurrence).as_ref() == Some(&id);
            let mut found = if frozen {
                self.previous.module_routes_named(&id, name).to_vec()
            } else {
                let mut found = match &binding.target {
                    ImportTarget::Module(path) => vec![ModuleImportRoute {
                        module: path.clone(),
                        bindings: Vec::new(),
                    }],
                    ImportTarget::Declaration { path, .. } => self.target(path, visiting),
                    ImportTarget::Wildcard(provider) => self.name(provider, name, visiting),
                };
                for route in &mut found {
                    route.bindings.insert(0, id.clone());
                }
                found
            };
            if wildcard {
                wildcards.append(&mut found)
            } else {
                routes.append(&mut found)
            }
        }
        // Explicit imports take precedence over wildcard imports in this namespace.
        let mut has_explicit = routes.iter().any(|route| !route.bindings.is_empty());
        if !has_explicit && !wildcards.is_empty() {
            for binding in self.imports.bindings_in(module) {
                if binding.local_name.as_deref() == Some(name) {
                    if let ImportTarget::Declaration { path, .. } = &binding.target {
                        if self.reachable_target(path, &mut HashSet::from([key.clone()])) {
                            has_explicit = true;
                            break;
                        }
                    }
                }
            }
        }
        if !has_explicit {
            routes.extend(wildcards);
        }
        visiting.remove(&key);
        // Cycle-dependent results must not be reused for another entry point.
        if top_level {
            self.memo.insert(key, routes.clone());
        }
        routes
    }

    fn names(&self, module: &Path, visited: &mut HashSet<Path>, names: &mut HashSet<String>) {
        if !visited.insert(module.clone()) {
            return;
        }
        for child in self.modules {
            if child.parent().as_ref() == Some(module) {
                if let Some(PathComponent::Name(name)) = child.last() {
                    names.insert(name.clone());
                }
            }
        }
        for (occurrence, binding) in self.imports.bindings_in(module).iter().enumerate() {
            let id = self.imports.binding_id(module, occurrence).unwrap();
            if self.previous.binding_id(module, occurrence).as_ref() == Some(&id) {
                if let Some(frozen) = self
                    .previous
                    .module_resolutions
                    .get(module)
                    .and_then(|entries| entries.get(occurrence))
                {
                    names.extend(frozen.keys().cloned());
                    continue;
                }
            }
            match &binding.target {
                ImportTarget::Wildcard(provider) => self.names(provider, visited, names),
                _ => {
                    if let Some(name) = &binding.local_name {
                        names.insert(name.clone());
                    }
                }
            }
        }
    }
}

impl Resolver<'_> {
    fn frozen(&self, id: &super::ImportBindingId) -> Option<&HashMap<String, Resolution>> {
        if self.previous.binding_id(&id.module, id.occurrence).as_ref() != Some(id) {
            return None;
        }
        self.previous
            .resolutions_by_binding
            .get(&id.module)?
            .get(id.occurrence)
    }
    fn namespace(&self, route: &ImportRoute) -> DeclarationNamespace {
        self.declarations.get(&route.declaration).unwrap().namespace
    }

    // Check which namespaces an explicit import can reach without returning
    // through its own name. A recursive lookup may have cut that path short
    // because another caller was already visiting it.
    fn reachable_namespaces(
        &self,
        path: &Path,
        visited: &mut HashSet<(Path, String)>,
        namespaces: &mut HashSet<DeclarationNamespace>,
    ) {
        let Path::Absolute(parts) = path else { return };
        let Some((name, module)) = parts.split_last() else {
            return;
        };
        self.reachable_name(
            &Path::Absolute(module.to_vec()),
            &name.to_string(),
            visited,
            namespaces,
        );
    }

    fn reachable_name(
        &self,
        module: &Path,
        name: &str,
        visited: &mut HashSet<(Path, String)>,
        namespaces: &mut HashSet<DeclarationNamespace>,
    ) {
        if !visited.insert((module.clone(), name.to_string())) {
            return;
        }
        for id in self.declarations.ids_named(module, name) {
            namespaces.insert(self.declarations.get(&id).unwrap().namespace);
        }
        for (occurrence, binding) in self.imports.bindings_in(module).iter().enumerate() {
            let id = self.imports.binding_id(module, occurrence).unwrap();
            if let Some(frozen) = self.frozen(&id) {
                if let Some(result) = frozen.get(name) {
                    namespaces.extend(result.blocked.iter().copied());
                    namespaces.extend(result.routes.iter().map(|route| self.namespace(route)));
                }
                continue;
            }
            match &binding.target {
                ImportTarget::Declaration { path, .. }
                    if binding.local_name.as_deref() == Some(name) =>
                {
                    self.reachable_namespaces(path, visited, namespaces)
                }
                ImportTarget::Wildcard(provider) => {
                    self.reachable_name(provider, name, visited, namespaces)
                }
                _ => {}
            }
        }
    }

    fn target(&mut self, path: &Path, visiting: &mut Vec<(Path, String)>) -> Resolution {
        let Path::Absolute(parts) = path else {
            return Resolution::default();
        };
        let Some((name, module)) = parts.split_last() else {
            return Resolution::default();
        };
        self.name(
            &Path::Absolute(module.to_vec()),
            &name.to_string(),
            visiting,
        )
    }

    fn name(
        &mut self,
        module: &Path,
        name: &str,
        visiting: &mut Vec<(Path, String)>,
    ) -> Resolution {
        let key = (module.clone(), name.to_string());
        if visiting.contains(&key) {
            return Resolution {
                cycle: true,
                ..Resolution::default()
            };
        }
        if let Some(result) = self.memo.get(&key) {
            return result.clone();
        }
        visiting.push(key.clone());
        let local: Vec<_> = self
            .declarations
            .ids_named(module, name)
            .into_iter()
            .map(|declaration| ImportRoute {
                declaration,
                bindings: Vec::new(),
            })
            .collect();
        let mut explicit = Vec::new();
        let mut wildcard = Vec::new();
        let mut reachable_explicit = HashSet::new();
        for (occurrence, binding) in self.imports.bindings_in(module).iter().enumerate() {
            let id = self.imports.binding_id(module, occurrence).unwrap();
            if let Some(frozen) = self.frozen(&id) {
                if matches!(binding.target, ImportTarget::Wildcard(_))
                    || binding.local_name.as_deref() == Some(name)
                {
                    let result = frozen.get(name).cloned().unwrap_or_default();
                    if matches!(binding.target, ImportTarget::Wildcard(_)) {
                        wildcard.push((binding.implicit, result));
                    } else {
                        explicit.push(result);
                    }
                }
                continue;
            }
            let mut result = match &binding.target {
                ImportTarget::Declaration { path, .. }
                    if binding.local_name.as_deref() == Some(name) =>
                {
                    self.target(path, visiting)
                }
                ImportTarget::Wildcard(provider) => self.name(provider, name, visiting),
                _ => continue,
            };
            if result.cycle {
                if let ImportTarget::Declaration { path, .. } = &binding.target {
                    self.reachable_namespaces(
                        path,
                        &mut HashSet::from([key.clone()]),
                        &mut reachable_explicit,
                    );
                }
            }
            for route in &mut result.routes {
                route.bindings.insert(0, id.clone());
            }
            if matches!(binding.target, ImportTarget::Wildcard(_)) {
                wildcard.push((binding.implicit, result));
            } else {
                explicit.push(result);
            }
        }
        visiting.pop();
        let mut explicit_namespaces: HashSet<_> = explicit
            .iter()
            .flat_map(|r| {
                r.routes
                    .iter()
                    .map(|route| self.namespace(route))
                    .chain(r.blocked.iter().copied())
            })
            .collect();
        explicit_namespaces.extend(reachable_explicit);
        // Compiler-installed prelude names are the outermost scope.
        // Explicit wildcard imports still participate in conflicts.
        let local_namespaces: HashSet<_> = local.iter()
            .map(|route| self.namespace(route))
            .filter(|ns| *ns != DeclarationNamespace::TraitMember)
            .collect();
        let mut sources = vec![Resolution {
            routes: local,
            ..Resolution::default()
        }];
        sources.extend(explicit);
        for (implicit, mut source) in wildcard {
            source
                .routes
                .retain(|route| !explicit_namespaces.contains(&self.namespace(route))
                    && !(implicit && local_namespaces.contains(&self.namespace(route))));
            source
                .blocked
                .retain(|ns| !explicit_namespaces.contains(ns) && !(implicit && local_namespaces.contains(ns)));
            sources.push(source);
        }
        let mut result = Resolution::default();
        let mut first_by_namespace: HashMap<DeclarationNamespace, Vec<DeclarationId>> =
            HashMap::new();
        for source in sources {
            result.cycle |= source.cycle;
            result.blocked.extend(source.blocked);
            let mut group: HashMap<DeclarationNamespace, Vec<DeclarationId>> = HashMap::new();
            for route in &source.routes {
                let ids = group.entry(self.namespace(route)).or_default();
                if !ids.contains(&route.declaration) {
                    ids.push(route.declaration.clone());
                }
            }
            for (namespace, ids) in group {
                if let Some(first) = first_by_namespace.get(&namespace) {
                    let same = first.len() == ids.len() && first.iter().all(|id| ids.contains(id));
                    let overload = namespace == DeclarationNamespace::TraitMember
                        || (namespace == DeclarationNamespace::Starlet
                            && first
                                .iter()
                                .chain(&ids)
                                .filter_map(|id| self.declarations.get(id))
                                .map(|d| &d.symbol)
                                .all(|symbol| {
                                    Some(symbol)
                                        == first
                                            .first()
                                            .and_then(|id| self.declarations.get(id))
                                            .map(|d| &d.symbol)
                                }));
                    if !same && !overload {
                        result.blocked.insert(namespace);
                    }
                } else {
                    first_by_namespace.insert(namespace, ids);
                }
            }
            for route in source.routes {
                if !result.routes.contains(&route) {
                    result.routes.push(route);
                }
            }
        }
        let (usable, blocked): (Vec<_>, Vec<_>) = result
            .routes
            .into_iter()
            .partition(|route| !result.blocked.contains(&self.namespace(route)));
        result.usable_len = usable.len();
        result.routes = usable.into_iter().chain(blocked).collect();
        if !result.cycle {
            self.memo.insert(key, result.clone());
        }
        result
    }

    fn names(&self, module: &Path, visited: &mut HashSet<Path>, names: &mut HashSet<String>) {
        if !visited.insert(module.clone()) {
            return;
        }
        for id in self.declarations.active_ids(module) {
            names.insert(self.declarations.get(&id).unwrap().name.clone());
        }
        for (occurrence, binding) in self.imports.bindings_in(module).iter().enumerate() {
            let id = self.imports.binding_id(module, occurrence).unwrap();
            if let Some(frozen) = self.frozen(&id) {
                names.extend(frozen.keys().cloned());
                continue;
            }
            match &binding.target {
                ImportTarget::Declaration { .. } => {
                    if let Some(name) = &binding.local_name {
                        names.insert(name.clone());
                    }
                }
                ImportTarget::Wildcard(provider) => self.names(provider, visited, names),
                ImportTarget::Module(_) => {}
            }
        }
    }
}

fn wildcard_reaches(
    module: &Path,
    destination: &Path,
    imports: &ImportIndex,
    visited: &mut HashSet<Path>,
) -> bool {
    if module == destination {
        return true;
    }
    if !visited.insert(module.clone()) {
        return false;
    }
    imports
        .bindings_in(module)
        .iter()
        .any(|binding| match &binding.target {
            ImportTarget::Wildcard(next) => wildcard_reaches(next, destination, imports, visited),
            _ => false,
        })
}

pub(super) fn build(
    root: &Path,
    root_items: &[Item],
    discovered: &HashMap<Path, Vec<Item>>,
    known_modules: &[Path],
    declarations: &DeclarationIndex,
    previous: &ImportIndex,
) -> Result<ImportIndex, Error> {
    let mut modules: Vec<_> = known_modules
        .iter()
        .filter(|module| {
            !discovered.keys().any(|child| {
                matches!((module, child),
            (Path::Absolute(m), Path::Absolute(c)) if m.starts_with(c))
            })
        })
        .cloned()
        .collect();
    modules.extend(discovered.keys().cloned());
    modules.push(root.clone());
    for (module, items) in discovered {
        collect_declared_modules(module, items, &mut modules);
    }
    collect_declared_modules(root, root_items, &mut modules);
    modules.sort();
    modules.dedup();
    let mut index = ImportIndex::default();
    index.by_module = previous.by_module.clone();
    index.generations = previous.generations.clone();
    index.retired_bindings = previous.retired_bindings.clone();
    for (module, bindings) in &previous.by_module {
        if discovered.keys().any(|child| {
            matches!((module, child),
            (Path::Absolute(m), Path::Absolute(c)) if m.starts_with(c))
        }) {
            for (occurrence, binding) in bindings.iter().enumerate() {
                let id = previous.binding_id(module, occurrence).unwrap();
                index.retired_bindings.insert(
                    id.clone(),
                    RetiredBinding {
                        binding: binding.clone(),
                        providers: previous.providers(&id).to_vec(),
                        resolutions: previous
                            .resolutions_by_binding
                            .get(module)
                            .and_then(|entries| entries.get(occurrence))
                            .cloned()
                            .unwrap_or_default(),
                        module_routes: previous
                            .module_resolutions
                            .get(module)
                            .and_then(|entries| entries.get(occurrence))
                            .cloned()
                            .unwrap_or_default(),
                    },
                );
            }
        }
    }
    for (module, generation) in &mut index.generations {
        if discovered.keys().any(|child| {
            matches!((module, child),
            (Path::Absolute(m), Path::Absolute(c)) if m.starts_with(c))
        }) {
            *generation += 1;
        }
    }
    for module in discovered.keys().chain(std::iter::once(root)) {
        index.generations.entry(module.clone()).or_insert(0);
    }
    // Declaring a submodule creates a new Module and its using table.
    index.by_module.retain(|module, _| {
        !discovered.keys().any(|child| match (module, child) {
            (Path::Absolute(m), Path::Absolute(c)) => m.starts_with(c),
            _ => false,
        })
    });
    for (module, items) in std::iter::once((root, root_items)).chain(
        discovered
            .iter()
            .map(|(path, items)| (path, items.as_slice())),
    ) {
        for item in items {
            let ItemBody::Decl(Decl::Use(glob)) = &item.body else {
                continue;
            };
            for (name, path) in glob.flatten() {
                let absolute = module.concat_path(&path);
                let target = match resolve_module_prefix(&absolute, &modules) {
                    Some((provider, rest)) if rest.is_empty() => ImportTarget::Module(provider),
                    _ if matches!(absolute.last(), Some(PathComponent::Wildcard)) => {
                        ImportTarget::Wildcard(absolute.parent().unwrap())
                    }
                    _ => ImportTarget::Declaration {
                        path: absolute,
                        providers: Vec::new(),
                    },
                };
                index
                    .by_module
                    .entry(module.clone())
                    .or_default()
                    .push(ImportBinding {
                        module: module.clone(),
                        local_name: (name != "<wildcard>").then_some(name),
                        target,
                        implicit: false,
                    });
            }
        }
    }
    // The legacy module declaration installs this implicit import in children.
    let implicit_prelude = !matches!(root.first(), Some(PathComponent::Name(name)) if name == "core" || name == "prelude");
    let prelude = Path::absolute(vec!["prelude"]);
    if implicit_prelude && modules.contains(&prelude) {
        for module in discovered.keys() {
            index
                .by_module
                .entry(module.clone())
                .or_default()
                .push(ImportBinding {
                    module: module.clone(),
                    local_name: None,
                    target: ImportTarget::Wildcard(prelude.clone()),
                    implicit: true,
                });
        }
    }

    let mut resolver = Resolver {
        imports: &index,
        previous,
        declarations,
        memo: HashMap::new(),
    };
    let mut scopes: HashMap<Path, HashMap<String, Resolution>> = HashMap::new();
    for module in &modules {
        let mut names = HashSet::new();
        resolver.names(module, &mut HashSet::new(), &mut names);
        let mut names: Vec<_> = names.into_iter().collect();
        names.sort();
        let scope = names
            .into_iter()
            .map(|name| {
                let result = resolver.name(module, &name, &mut Vec::new());
                (name, result)
            })
            .collect();
        scopes.insert(module.clone(), scope);
    }
    let mut module_resolver = ModuleResolver {
        imports: &index,
        previous,
        modules: &modules,
        memo: HashMap::new(),
    };
    let mut module_scopes = HashMap::new();
    for module in &modules {
        let mut names = HashSet::new();
        module_resolver.names(module, &mut HashSet::new(), &mut names);
        let mut scope = HashMap::new();
        for name in names {
            let routes = module_resolver.name(module, &name, &mut HashSet::new());
            if !routes.is_empty() {
                scope.insert(name, routes);
            }
        }
        module_scopes.insert(module.clone(), scope);
    }
    let mut module_resolutions = HashMap::new();
    let mut resolutions_by_binding = HashMap::new();
    let mut providers_by_binding = HashMap::new();
    let mut issues = Vec::new();
    let mut conflicts = Vec::new();
    for (module, scope) in &scopes {
        for (name, result) in scope {
            for namespace in &result.blocked {
                let mut providers = Vec::new();
                let mut bindings = Vec::new();
                for route in &result.routes {
                    if resolver.namespace(route) != *namespace {
                        continue;
                    }
                    if !providers.contains(&route.declaration) {
                        providers.push(route.declaration.clone());
                    }
                    if let Some(id) = route.bindings.first() {
                        if !bindings.contains(id) {
                            bindings.push(id.clone());
                        }
                    }
                }
                conflicts.push(ImportConflict {
                    module: module.clone(),
                    local_name: name.clone(),
                    namespace: Some(*namespace),
                    bindings,
                    providers,
                    module_providers: Vec::new(),
                });
            }
        }
        let bindings = index.bindings_in(module);
        let mut resolutions = Vec::new();
        let mut providers = Vec::new();
        let mut module_bindings = Vec::new();
        for (occurrence, binding) in bindings.iter().enumerate() {
            let id = index.binding_id(module, occurrence).unwrap();
            let mut module_routes = HashMap::new();
            if previous.binding_id(module, occurrence).as_ref() == Some(&id) {
                if let Some(old) = previous
                    .module_resolutions
                    .get(module)
                    .and_then(|entries| entries.get(occurrence))
                {
                    module_routes = old.clone();
                }
            } else {
                match &binding.target {
                    ImportTarget::Module(path) => {
                        if let Some(name) = &binding.local_name {
                            module_routes.insert(
                                name.clone(),
                                vec![ModuleImportRoute {
                                    module: path.clone(),
                                    bindings: vec![id.clone()],
                                }],
                            );
                        }
                    }
                    ImportTarget::Declaration { path, .. } => {
                        let mut routes = module_resolver.target(path, &mut HashSet::new());
                        for route in &mut routes {
                            route.bindings.insert(0, id.clone());
                        }
                        if !routes.is_empty() {
                            if let Some(name) = &binding.local_name {
                                module_routes.insert(name.clone(), routes);
                            }
                        }
                    }
                    ImportTarget::Wildcard(provider) => {
                        if let Some(exports) = module_scopes.get(provider) {
                            for (name, routes) in exports {
                                let mut routes = routes.clone();
                                for route in &mut routes {
                                    route.bindings.insert(0, id.clone());
                                }
                                module_routes.insert(name.clone(), routes);
                            }
                        }
                    }
                }
            }
            let mut resolved = HashMap::new();
            if let Some(frozen) = resolver.frozen(&id) {
                resolved = frozen.clone();
                issues.extend(
                    previous
                        .issues
                        .iter()
                        .filter(|issue| issue.binding == id)
                        .cloned(),
                );
            } else {
                match &binding.target {
                    ImportTarget::Declaration { path, .. } => {
                        let mut result = resolver.target(path, &mut Vec::new());
                        if (result.cycle || (result.routes.is_empty() && result.blocked.is_empty()))
                            && module_routes.is_empty()
                        {
                            issues.push(ImportIssue {
                                binding: id.clone(),
                                path: path.clone(),
                                kind: if result.cycle {
                                    ImportIssueKind::ReexportCycle
                                } else {
                                    ImportIssueKind::UnresolvedPath
                                },
                            });
                        }
                        for route in &mut result.routes {
                            route.bindings.insert(0, id.clone());
                        }
                        if let Some(name) = &binding.local_name {
                            resolved.insert(name.clone(), result);
                        }
                    }
                    ImportTarget::Wildcard(provider) => {
                        if !modules.contains(provider) {
                            issues.push(ImportIssue {
                                binding: id.clone(),
                                path: provider.clone(),
                                kind: ImportIssueKind::UnresolvedPath,
                            });
                        } else if wildcard_reaches(provider, module, &index, &mut HashSet::new()) {
                            issues.push(ImportIssue {
                                binding: id.clone(),
                                path: provider.clone(),
                                kind: ImportIssueKind::ReexportCycle,
                            });
                        }
                        if let Some(exports) = scopes.get(provider) {
                            for (name, result) in exports {
                                let mut result = result.clone();
                                for route in &mut result.routes {
                                    route.bindings.insert(0, id.clone());
                                }
                                if !result.routes.is_empty() || !result.blocked.is_empty() {
                                    resolved.insert(name.clone(), result);
                                }
                            }
                        }
                    }
                    ImportTarget::Module(_) => {}
                }
            }
            module_bindings.push(module_routes);
            let mut ids = Vec::new();
            for result in resolved.values() {
                for route in result.usable_routes() {
                    if !ids.contains(&route.declaration) {
                        ids.push(route.declaration.clone());
                    }
                }
            }
            ids.sort();
            resolutions.push(resolved);
            providers.push(ids);
        }
        for (name, routes) in &module_scopes[module] {
            if routes.iter().any(|route| route.module != routes[0].module) {
                let mut ids = Vec::new();
                let mut module_providers = Vec::new();
                for route in routes {
                    if !module_providers.contains(&route.module) {
                        module_providers.push(route.module.clone());
                    }
                    if let Some(id) = route.bindings.first() {
                        if !ids.contains(id) {
                            ids.push(id.clone());
                        }
                    }
                }
                conflicts.push(ImportConflict {
                    module: module.clone(),
                    local_name: name.clone(),
                    namespace: None,
                    bindings: ids,
                    providers: Vec::new(),
                    module_providers,
                });
            }
        }
        module_resolutions.insert(module.clone(), module_bindings);
        resolutions_by_binding.insert(module.clone(), resolutions);
        providers_by_binding.insert(module.clone(), providers);
    }
    drop(resolver);
    drop(module_resolver);
    index.module_scopes = module_scopes;
    index.module_resolutions = module_resolutions;
    index.resolutions_by_binding = resolutions_by_binding;
    index.providers_by_binding = providers_by_binding;
    index.conflicts = conflicts;
    index.issues = issues;
    for (module, bindings) in &mut index.by_module {
        for (occurrence, binding) in bindings.iter_mut().enumerate() {
            if let ImportTarget::Declaration { providers, .. } = &mut binding.target {
                *providers = index.providers_by_binding[module][occurrence]
                    .iter()
                    .filter_map(|id| declarations.get(id).cloned())
                    .collect();
            }
        }
    }
    Ok(index)
}
