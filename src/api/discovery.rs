use std::collections::HashMap;

use crate::api::{load_module_src, parse, SubmissionErrorKind, SubmissionSources};
use crate::source::{SourceMap, SourceOrigin};
use crate::error::Error;
pub use crate::module::DeclarationId;
use crate::module::{Path, PathComponent, Symbol};
use crate::syntax::ast::{Decl, Item, ItemBody, ModuleDecl, Pat, RawVariantBody, Stmt};

mod import_resolution;
mod declaration_validation;
#[cfg(test)]
mod index_tests;

pub use declaration_validation::{
    validate_module_declarations, DeclarationConflict, DeclarationConflictKind, DeclarationSite,
};

#[derive(Copy, Clone, Debug, PartialEq, Eq, Hash)]
pub enum DeclarationNamespace {
    TypeConstructor,
    ValueConstructor,
    Trait,
    TraitMember,
    Value,
    Starlet,
}

#[derive(Copy, Clone, Debug, PartialEq, Eq, Hash)]
pub enum DeclarationOrigin {
    Source,
    Bootstrap,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Declaration {
    pub module: Path,
    pub name: String,
    pub symbol: Symbol,
    pub namespace: DeclarationNamespace,
    /// Canonical trait symbol for TraitMember entries. Trait members keep the
    /// existing name-based `Symbol` representation, so the owner is separate.
    pub owner: Option<Symbol>,
    pub origin: DeclarationOrigin,
    occurrence: usize,
    pub(crate) trait_signature: Option<(usize, Vec<String>)>,
}

impl Declaration {
    fn new(
        module: &Path,
        name: String,
        namespace: DeclarationNamespace,
        owner: Option<Symbol>,
        origin: DeclarationOrigin,
    ) -> Self {
        let symbol = if namespace == DeclarationNamespace::TraitMember {
            Symbol::Method(name.clone())
        } else {
            Symbol::Unique(module.concat(&[PathComponent::Name(name.clone())]))
        };
        Self { module: module.clone(), name, symbol, namespace, owner, origin, occurrence: 0, trait_signature: None }
    }
}

/// Enumerate the declarations indexed from one source item. The optional
/// position identifies a constructor or trait member within its declaration.
fn visit_source_declarations(
    module: &Path,
    item: &Item,
    mut visit: impl FnMut(Declaration, Option<usize>),
) {
    let trait_signature = match &item.body {
        ItemBody::Decl(Decl::Trait(def)) => Some((
            def.params.len(),
            def.members.iter().map(|member| member.name.clone()).collect::<Vec<_>>(),
        )),
        _ => None,
    };
    let mut emit = |name: String, namespace, owner, part| {
        let mut declaration = Declaration::new(module, name, namespace, owner, DeclarationOrigin::Source);
        if namespace == DeclarationNamespace::Trait {
            declaration.trait_signature = trait_signature.clone();
        }
        visit(declaration, part);
    };
    match &item.body {
        ItemBody::Decl(Decl::RawType(def)) => {
            emit(def.name.clone(), DeclarationNamespace::TypeConstructor, None, None);
            for (index, variant) in def.variants.iter().enumerate() {
                let name = match &variant.body {
                    RawVariantBody::Unit(name) | RawVariantBody::Tuple(name, _) => name,
                };
                emit(name.clone(), DeclarationNamespace::ValueConstructor, None, Some(index));
            }
        }
        ItemBody::Decl(Decl::Trait(def)) => {
            emit(def.name.clone(), DeclarationNamespace::Trait, None, None);
            let owner = Symbol::Unique(module.concat(&[PathComponent::Name(def.name.clone())]));
            for (index, member) in def.members.iter().enumerate() {
                emit(member.name.clone(), DeclarationNamespace::TraitMember, Some(owner.clone()), Some(index));
            }
        }
        ItemBody::Decl(Decl::RawStarlet(def)) => {
            emit(def.name.clone(), DeclarationNamespace::Starlet, None, None);
        }
        ItemBody::Stmt(Stmt::Let(pattern, _) | Stmt::LetRec(pattern, _)) => {
            let mut names = Vec::new();
            collect_pattern_names(pattern, &mut names);
            for name in names {
                emit(name, DeclarationNamespace::Value, None, None);
            }
        }
        _ => {}
    }
}

#[derive(Clone, Debug, Default)]
pub struct DeclarationIndex {
    by_module: HashMap<Path, Vec<Declaration>>,
    active: HashMap<(Path, DeclarationNamespace, String), Vec<usize>>,
    next_occurrence: HashMap<Path, usize>,
}

impl DeclarationIndex {
    /// Check new source declarations against earlier submissions before the
    /// active index can replace them. Starlets and impls have their own checks.
    pub(super) fn existing_conflict(&self, module: &Path, item: &Item) -> Option<String> {
        let mut conflict = None;
        visit_source_declarations(module, item, |decl, _| {
            if conflict.is_some() || decl.namespace == DeclarationNamespace::Starlet { return; }
            if self.ids_in_namespace(module, decl.namespace, &decl.name).iter().any(|id|
                self.get(id).is_some_and(|old| old.owner == decl.owner))
            {
                conflict = Some(format!("duplicate {:?} `{}` in {}", decl.namespace, decl.name, module));
            }
        });
        conflict
    }

    pub(crate) fn trait_signature(&self, symbol: &Symbol) -> Option<(usize, &[String])> {
        let Symbol::Unique(path) = symbol else { return None };
        self.at_path(path).into_iter()
            .find(|declaration| declaration.namespace == DeclarationNamespace::Trait)
            .and_then(|declaration| declaration.trait_signature.as_ref())
            .map(|(arity, members)| (*arity, members.as_slice()))
    }

    /// A newly declared submodule replaces the module and its descendants.
    /// Keep occurrences addressable for imports resolved in earlier submissions.
    pub(super) fn retire_module_tree(&mut self, module: &Path) {
        self.active.retain(|(candidate, _, _), _| {
            !matches!((candidate, module), (Path::Absolute(path), Path::Absolute(prefix)) if path.starts_with(prefix))
        });
    }

    /// Return the ID of the declaration at this position in `declarations_in`.
    pub fn id_at(&self, module: &Path, position: usize) -> Option<DeclarationId> {
        let declaration = self.declarations_in(module).get(position)?;
        Some(DeclarationId { module: module.clone(), occurrence: declaration.occurrence })
    }

    pub fn get(&self, id: &DeclarationId) -> Option<&Declaration> {
        let declarations = self.declarations_in(&id.module);
        let position = declarations.binary_search_by_key(&id.occurrence, |decl| decl.occurrence).ok()?;
        Some(&declarations[position])
    }

    pub(super) fn rollback(&mut self, mut saved: Self) {
        // Failed IDs may have appeared in a diagnostic. Keep the allocation
        // cursor even though their declarations and active entries are removed.
        saved.next_occurrence = std::mem::take(&mut self.next_occurrence);
        *self = saved;
    }

    fn append(&mut self, module: &Path, mut declaration: Declaration) -> usize {
        let next = self.next_occurrence.entry(module.clone()).or_default();
        let occurrence = *next;
        *next += 1;
        declaration.occurrence = occurrence;
        self.by_module.entry(module.clone()).or_default().push(declaration);
        occurrence
    }

    pub fn ids_at_path(&self, path: &Path) -> Vec<DeclarationId> {
        let Path::Absolute(parts) = path else {
            return Vec::new();
        };
        let Some((name, module_parts)) = parts.split_last() else {
            return Vec::new();
        };
        let module = Path::Absolute(module_parts.to_vec());
        self.ids_named(&module, &name.to_string())
    }

    /// Active occurrences for a name. A later submission replaces the binding
    /// for that name and namespace while old IDs remain valid in the index.
    pub fn ids_named(&self, module: &Path, name: &str) -> Vec<DeclarationId> {
        let mut ids: Vec<_> = self
            .active
            .iter()
            .filter(|((m, _, n), _)| m == module && n == name)
            .flat_map(|(_, occurrences)| {
                occurrences.iter().map(|occurrence| DeclarationId {
                    module: module.clone(),
                    occurrence: *occurrence,
                })
            })
            .collect();
        ids.sort_by_key(|id| id.occurrence);
        ids
    }

    /// Active occurrences in one namespace.
    pub fn ids_in_namespace(
        &self,
        module: &Path,
        namespace: DeclarationNamespace,
        name: &str,
    ) -> Vec<DeclarationId> {
        self.active
            .get(&(module.clone(), namespace, name.to_string()))
            .into_iter()
            .flatten()
            .map(|&occurrence| DeclarationId {
                module: module.clone(),
                occurrence,
            })
            .collect()
    }

    fn active_ids(&self, module: &Path) -> Vec<DeclarationId> {
        let mut ids: Vec<_> = self
            .active
            .iter()
            .filter(|((m, _, _), _)| m == module)
            .flat_map(|(_, occurrences)| {
                occurrences.iter().map(|occurrence| DeclarationId {
                    module: module.clone(),
                    occurrence: *occurrence,
                })
            })
            .collect();
        ids.sort_by_key(|id| id.occurrence);
        ids
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ImportTarget {
    Module(Path),
    Declaration {
        path: Path,
        providers: Vec<Declaration>,
    },
    Wildcard(Path),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ImportBinding {
    pub module: Path,
    /// `None` represents a wildcard import clause.
    pub local_name: Option<String>,
    pub target: ImportTarget,
    /// Compiler-installed prelude import.
    pub implicit: bool,
}

#[derive(Clone, Debug, Default)]
pub struct ImportIndex {
    by_module: HashMap<Path, Vec<ImportBinding>>,
    generations: HashMap<Path, usize>,
    retired_bindings: HashMap<ImportBindingId, RetiredBinding>,
    providers_by_binding: HashMap<Path, Vec<Vec<DeclarationId>>>,
    resolutions_by_binding: HashMap<Path, Vec<HashMap<String, import_resolution::Resolution>>>,
    module_resolutions: HashMap<Path, Vec<HashMap<String, Vec<ModuleImportRoute>>>>,
    module_scopes: HashMap<Path, HashMap<String, Vec<ModuleImportRoute>>>,
    conflicts: Vec<ImportConflict>,
    issues: Vec<ImportIssue>,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct ImportBindingId {
    pub module: Path,
    pub generation: usize,
    pub occurrence: usize,
}

/// One route from an import binding to a declaration, in traversal order.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ImportRoute {
    pub declaration: DeclarationId,
    pub bindings: Vec<ImportBindingId>,
}

/// A module exposed through an import, with the bindings traversed to reach it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ModuleImportRoute {
    pub module: Path,
    pub bindings: Vec<ImportBindingId>,
}

#[derive(Clone, Debug)]
struct RetiredBinding {
    binding: ImportBinding,
    providers: Vec<DeclarationId>,
    resolutions: HashMap<String, import_resolution::Resolution>,
    module_routes: HashMap<String, Vec<ModuleImportRoute>>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ImportConflict {
    pub module: Path,
    pub local_name: String,
    pub namespace: Option<DeclarationNamespace>,
    pub bindings: Vec<ImportBindingId>,
    pub providers: Vec<DeclarationId>,
    /// Conflicting module targets when `namespace` is `None`.
    pub module_providers: Vec<Path>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ImportIssue {
    pub binding: ImportBindingId,
    pub path: Path,
    pub kind: ImportIssueKind,
}

#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum ImportIssueKind {
    UnresolvedPath,
    ReexportCycle,
}

impl ImportIndex {
    pub(super) fn mark_implicit(&mut self, module: &Path) {
        if let Some(bindings) = self.by_module.get_mut(module) {
            for binding in bindings { binding.implicit = true; }
        }
    }

    pub fn bindings_in(&self, module: &Path) -> &[ImportBinding] {
        self.by_module.get(module).map(Vec::as_slice).unwrap_or(&[])
    }

    pub fn lookup(&self, module: &Path, local_name: &str) -> Vec<&ImportBinding> {
        self.bindings_in(module)
            .iter()
            .filter(|binding| binding.local_name.as_deref() == Some(local_name))
            .collect()
    }

    pub fn wildcards_in(&self, module: &Path) -> Vec<&ImportBinding> {
        self.bindings_in(module)
            .iter()
            .filter(|binding| binding.local_name.is_none())
            .collect()
    }

    pub fn binding_id(&self, module: &Path, occurrence: usize) -> Option<ImportBindingId> {
        (occurrence < self.bindings_in(module).len()).then(|| ImportBindingId {
            module: module.clone(),
            generation: self.generations.get(module).copied().unwrap_or(0),
            occurrence,
        })
    }

    /// Retrieve a binding, including one retained for an earlier re-export route.
    pub fn binding(&self, id: &ImportBindingId) -> Option<&ImportBinding> {
        if self.current_binding(id) {
            self.bindings_in(&id.module).get(id.occurrence)
        } else {
            self.retired_bindings.get(id).map(|entry| &entry.binding)
        }
    }

    fn current_binding(&self, id: &ImportBindingId) -> bool {
        self.generations.get(&id.module).copied().unwrap_or(0) == id.generation
    }

    pub fn providers(&self, id: &ImportBindingId) -> &[DeclarationId] {
        if !self.current_binding(id) {
            return self
                .retired_bindings
                .get(id)
                .map(|entry| entry.providers.as_slice())
                .unwrap_or(&[]);
        }
        self.providers_by_binding
            .get(&id.module)
            .and_then(|providers| providers.get(id.occurrence))
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    /// Find providers under the name exposed by this binding. A re-export
    /// can expose a name different from the declaration's original name.
    pub fn providers_named(
        &self,
        id: &ImportBindingId,
        name: &str,
        _declarations: &DeclarationIndex,
    ) -> Vec<DeclarationId> {
        let mut ids = Vec::new();
        for route in self.routes_named(id, name) {
            if !ids.contains(&route.declaration) {
                ids.push(route.declaration.clone());
            }
        }
        ids
    }

    pub fn routes_named(&self, id: &ImportBindingId, name: &str) -> &[ImportRoute] {
        if !self.current_binding(id) {
            return self
                .retired_bindings
                .get(id)
                .and_then(|entry| entry.resolutions.get(name))
                .map(import_resolution::Resolution::usable_routes)
                .unwrap_or(&[]);
        }
        self.resolutions_by_binding
            .get(&id.module)
            .and_then(|bindings| bindings.get(id.occurrence))
            .and_then(|names| names.get(name))
            .map(import_resolution::Resolution::usable_routes)
            .unwrap_or(&[])
    }

    pub fn conflicts(&self) -> &[ImportConflict] {
        &self.conflicts
    }

    pub fn issues(&self) -> &[ImportIssue] {
        &self.issues
    }

    /// Return the unambiguous target in the module namespace. Declaration
    /// aliases with the same name belong to other namespaces.
    pub fn module_alias_target(&self, module: &Path, local_name: &str) -> Option<&Path> {
        let routes = self.module_scopes.get(module)?.get(local_name)?;
        let first = &routes.first()?.module;
        routes
            .iter()
            .all(|route| &route.module == first)
            .then_some(first)
    }

    /// Module targets exposed by this binding under the requested name.
    pub fn module_routes_named(&self, id: &ImportBindingId, name: &str) -> &[ModuleImportRoute] {
        if !self.current_binding(id) {
            return self
                .retired_bindings
                .get(id)
                .and_then(|entry| entry.module_routes.get(name))
                .map(Vec::as_slice)
                .unwrap_or(&[]);
        }
        self.module_resolutions
            .get(&id.module)
            .and_then(|entries| entries.get(id.occurrence))
            .and_then(|names| names.get(name))
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    /// Expand the first component of a relative qualified name when it is an
    /// unambiguous module alias. This query is for ordinary name references;
    /// import target paths are intentionally not passed through it.
    pub fn expand_module_alias_prefix(&self, module: &Path, path: &Path) -> Option<Path> {
        let Path::Relative(parts) = path else {
            return None;
        };
        let PathComponent::Name(first) = parts.first()? else {
            return None;
        };
        self.module_alias_target(module, first)
            .map(|target| target.concat(&parts[1..]))
    }

    /// Collect declarations exposed by each matching import binding.
    /// Binding paths remain separate in the result.
    pub fn imported_declarations<'a>(
        &'a self,
        module: &Path,
        name: &str,
        declarations: &'a DeclarationIndex,
    ) -> Vec<&'a Declaration> {
        (0..self.bindings_in(module).len())
            .flat_map(|occurrence| {
                self.providers_named(
                    &self.binding_id(module, occurrence).unwrap(),
                    name,
                    declarations,
                )
            })
            .filter_map(|id| declarations.get(&id))
            .collect()
    }
}

pub(super) fn build_import_index(
    root: &Path,
    root_items: &[Item],
    discovered: &HashMap<Path, Vec<Item>>,
    known_modules: &[Path],
    declarations: &DeclarationIndex,
    previous: &ImportIndex,
) -> Result<ImportIndex, Error> {
    import_resolution::build(
        root,
        root_items,
        discovered,
        known_modules,
        declarations,
        previous,
    )
}

fn collect_declared_modules(module: &Path, items: &[Item], modules: &mut Vec<Path>) {
    for item in items {
        if let ItemBody::Decl(Decl::Mod(ModuleDecl { name, items: Some(children), .. })) = &item.body {
            let child = module.concat(&[PathComponent::Name(name.clone())]);
            modules.push(child.clone());
            collect_declared_modules(&child, children, modules);
        }
    }
}

fn resolve_module_prefix(path: &Path, modules: &[Path]) -> Option<(Path, Vec<PathComponent>)> {
    let Path::Absolute(parts) = path else {
        return None;
    };
    modules
        .iter()
        .filter_map(|module| match module {
            Path::Absolute(prefix) if parts.starts_with(prefix) => {
                Some((module, parts[prefix.len()..].to_vec()))
            }
            _ => None,
        })
        .max_by_key(|(module, _)| module.len())
        .map(|(module, rest)| (module.clone(), rest))
}

impl DeclarationIndex {
    pub fn declarations_in(&self, module: &Path) -> &[Declaration] {
        self.by_module.get(module).map(Vec::as_slice).unwrap_or(&[])
    }

    /// Find indexed declarations at a canonical module path. The final path
    /// component is the declaration name; all preceding components identify
    /// the provider module.
    pub fn at_path(&self, path: &Path) -> Vec<&Declaration> {
        let Path::Absolute(parts) = path else {
            return Vec::new();
        };
        if parts.is_empty() {
            return Vec::new();
        }
        let (name, module_parts) = parts.split_last().expect("checked non-empty");
        let module = Path::Absolute(module_parts.to_vec());
        self.ids_named(&module, &name.to_string())
            .iter()
            .filter_map(|id| self.get(id))
            .collect()
    }

    /// Return every matching declaration. Multiple results are intentional:
    /// callers must not infer a duplicate-name rule from index insertion.
    pub fn lookup<'a>(
        &'a self,
        module: &Path,
        namespace: DeclarationNamespace,
        name: &str,
    ) -> Vec<&'a Declaration> {
        self.ids_in_namespace(module, namespace, name)
            .iter()
            .filter_map(|id| self.get(id))
            .collect()
    }

    pub fn register_bootstrap(
        &mut self,
        module: &Path,
        name: impl Into<String>,
        namespace: DeclarationNamespace,
    ) {
        let name = name.into();
        let occurrence = self.append(module, Declaration::new(
            module, name.clone(), namespace, None, DeclarationOrigin::Bootstrap,
        ));
        self.active
            .entry((module.clone(), namespace, name))
            .or_default()
            .push(occurrence);
    }

    pub fn index_source_items(&mut self, module: &Path, items: &[Item]) {
        let mut added: HashMap<(DeclarationNamespace, String), Vec<usize>> = HashMap::new();
        for item in items {
            visit_source_declarations(module, item, |declaration, _| {
                let key = (declaration.namespace, declaration.name.clone());
                let occurrence = self.append(module, declaration);
                added.entry(key).or_default().push(occurrence);
            });
        }
        for ((namespace, name), occurrences) in added {
            let entry = self
                .active
                .entry((module.clone(), namespace, name))
                .or_default();
            if matches!(
                namespace,
                DeclarationNamespace::TraitMember | DeclarationNamespace::Starlet
            ) {
                entry.extend(occurrences);
            } else {
                *entry = occurrences;
            }
        }
    }
}

fn collect_pattern_names(pattern: &Pat, names: &mut Vec<String>) {
    pattern.visit_bindings(&mut |symbol| {
        if let Symbol::Unresolved(Path::Relative(parts)) = symbol {
            if let [PathComponent::Name(name)] = parts.as_slice() {
                names.push(name.clone());
            }
        }
    });
}

/// Discover and parse all child modules without compiling or evaluating them.
pub(super) fn discover_module_items(
    root: &Path,
    items: &[Item],
    map: &mut SourceMap,
    sources: &mut SubmissionSources,
) -> Result<HashMap<Path, Vec<Item>>, SubmissionErrorKind> {
    let mut discovered = HashMap::new();
    discover_children(root, items, map, sources, &mut discovered)?;
    Ok(discovered)
}

fn discover_children(
    parent: &Path,
    items: &[Item],
    map: &mut SourceMap,
    sources: &mut SubmissionSources,
    discovered: &mut HashMap<Path, Vec<Item>>,
) -> Result<(), SubmissionErrorKind> {
    // Validate each parsed module before inserting any children by path.
    validate_module_declarations(parent, items)
        .map_err(|conflict| Error::Message(conflict.to_string()))?;
    for item in items {
        let ItemBody::Decl(Decl::Mod(ModuleDecl { name, items: inline_items, .. })) = &item.body else {
            continue;
        };
        let child = parent.concat(&[PathComponent::Name(name.clone())]);
        let child_items = match inline_items {
            Some(items) => items.clone(),
            None => {
                let (file, src) = load_module_src(&child)?;
                sources.parse(map, SourceOrigin::File(file.clone()), src.into(), parse)
                    .map_err(|kind| match kind {
                        SubmissionErrorKind::Parse { source, error } =>
                            SubmissionErrorKind::ModuleParse { source, file, error },
                        other => other,
                    })?
            }
        };
        discover_children(&child, &child_items, map, sources, discovered)?;
        discovered.insert(child, child_items);
    }
    Ok(())
}
