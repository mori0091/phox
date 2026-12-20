use std::collections::HashMap;

use crate::api::{load_module_src, parse};
use crate::error::Error;
use crate::module::{Path, PathComponent, Symbol};
use crate::syntax::ast::{Decl, Item, ItemBody, Pat, RawVariant, Stmt};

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
}

#[derive(Clone, Debug, Default)]
pub struct DeclarationIndex {
    by_module: HashMap<Path, Vec<Declaration>>,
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
}

#[derive(Clone, Debug, Default)]
pub struct ImportIndex {
    by_module: HashMap<Path, Vec<ImportBinding>>,
}

impl ImportIndex {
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

    /// Return an unambiguous module alias target for normal qualified-name
    /// expansion. Every binding with this name must refer to the same module.
    /// Repeated bindings to that module remain recorded but do not make
    /// expansion ambiguous; mixed or distinct targets return `None`.
    pub fn module_alias_target(&self, module: &Path, local_name: &str) -> Option<&Path> {
        let mut target = None;
        for binding in self.lookup(module, local_name) {
            let ImportTarget::Module(path) = &binding.target else {
                return None;
            };
            match target {
                None => target = Some(path),
                Some(previous) if previous == path => {}
                Some(_) => return None,
            }
        }
        target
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
}

pub(super) fn build_import_index(
    root: &Path,
    root_items: &[Item],
    discovered: &HashMap<Path, Vec<Item>>,
    known_modules: &[Path],
    declarations: &DeclarationIndex,
) -> Result<ImportIndex, Error> {
    let mut units = discovered.clone();
    units.insert(root.clone(), root_items.to_vec());
    let mut known_modules = known_modules.to_vec();
    for (module, items) in &units {
        collect_declared_modules(module, items, &mut known_modules);
    }
    known_modules.extend(units.keys().cloned());
    known_modules.sort();
    known_modules.dedup();
    let mut index = ImportIndex::default();

    for (module, items) in &units {
        for item in items {
            let ItemBody::Decl(Decl::Use(pathglob)) = &item.body else {
                continue;
            };
            for (local_name, path) in pathglob.flatten() {
                let absolute = match &path {
                    Path::Absolute(_) => path.clone(),
                    Path::Relative(_) => module.concat_path(&path),
                };
                let Some((provider, remainder)) = resolve_module_prefix(&absolute, &known_modules)
                else {
                    return Err(Error::UnknownPath(path.clone()));
                };
                let target = match remainder.as_slice() {
                    [] => ImportTarget::Module(provider),
                    [PathComponent::Wildcard] => ImportTarget::Wildcard(provider),
                    [PathComponent::Name(_)] => {
                        let providers = declarations
                            .declarations_in(&provider)
                            .iter()
                            .filter(|declaration| declaration.name == remainder[0].to_string())
                            .cloned()
                            .collect();
                        ImportTarget::Declaration {
                            path: absolute.clone(),
                            providers,
                        }
                    }
                    _ => return Err(Error::UnknownPath(Path::Relative(remainder))),
                };
                let local_name = if local_name == "<wildcard>" {
                    None
                } else {
                    Some(local_name)
                };
                index
                    .by_module
                    .entry(module.clone())
                    .or_default()
                    .push(ImportBinding {
                        module: module.clone(),
                        local_name,
                        target,
                    });
            }
        }
    }
    Ok(index)
}

fn collect_declared_modules(module: &Path, items: &[Item], modules: &mut Vec<Path>) {
    for item in items {
        if let ItemBody::Decl(Decl::Mod(name, Some(children))) = &item.body {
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

    /// Return every matching declaration. Multiple results are intentional:
    /// callers must not infer a duplicate-name rule from index insertion.
    pub fn lookup<'a>(
        &'a self,
        module: &Path,
        namespace: DeclarationNamespace,
        name: &str,
    ) -> Vec<&'a Declaration> {
        self.declarations_in(module)
            .iter()
            .filter(|declaration| declaration.namespace == namespace && declaration.name == name)
            .collect()
    }

    pub fn register_bootstrap(
        &mut self,
        module: &Path,
        name: impl Into<String>,
        namespace: DeclarationNamespace,
    ) {
        self.insert(module, name.into(), namespace, DeclarationOrigin::Bootstrap);
    }

    pub fn index_source_items(&mut self, module: &Path, items: &[Item]) {
        for item in items {
            match &item.body {
                ItemBody::Decl(Decl::RawType(def)) => {
                    self.insert(
                        module,
                        def.name.clone(),
                        DeclarationNamespace::TypeConstructor,
                        DeclarationOrigin::Source,
                    );
                    for variant in &def.variants {
                        let name = match variant {
                            RawVariant::Unit(name) | RawVariant::Tuple(name, _) => name,
                        };
                        self.insert(
                            module,
                            name.clone(),
                            DeclarationNamespace::ValueConstructor,
                            DeclarationOrigin::Source,
                        );
                    }
                }
                ItemBody::Decl(Decl::Trait(def)) => {
                    self.insert(
                        module,
                        def.name.clone(),
                        DeclarationNamespace::Trait,
                        DeclarationOrigin::Source,
                    );
                    for member in &def.members {
                        self.insert_with_owner(
                            module,
                            member.name.clone(),
                            DeclarationNamespace::TraitMember,
                            Some(Symbol::Unique(
                                module.concat(&[PathComponent::Name(def.name.clone())]),
                            )),
                            DeclarationOrigin::Source,
                        );
                    }
                }
                ItemBody::Decl(Decl::RawStarlet(def)) => {
                    self.insert(
                        module,
                        def.name.clone(),
                        DeclarationNamespace::Starlet,
                        DeclarationOrigin::Source,
                    );
                }
                ItemBody::Stmt(Stmt::Let(pattern, _) | Stmt::LetRec(pattern, _)) => {
                    let mut names = Vec::new();
                    collect_pattern_names(pattern, &mut names);
                    for name in names {
                        self.insert(
                            module,
                            name,
                            DeclarationNamespace::Value,
                            DeclarationOrigin::Source,
                        );
                    }
                }
                _ => {}
            }
        }
    }

    fn insert(
        &mut self,
        module: &Path,
        name: String,
        namespace: DeclarationNamespace,
        origin: DeclarationOrigin,
    ) {
        self.insert_with_owner(module, name, namespace, None, origin);
    }

    fn insert_with_owner(
        &mut self,
        module: &Path,
        name: String,
        namespace: DeclarationNamespace,
        owner: Option<Symbol>,
        origin: DeclarationOrigin,
    ) {
        let symbol = if namespace == DeclarationNamespace::TraitMember {
            Symbol::trait_member(name.clone())
        } else {
            Symbol::Unique(module.concat(&[PathComponent::Name(name.clone())]))
        };
        self.by_module
            .entry(module.clone())
            .or_default()
            .push(Declaration {
                module: module.clone(),
                name,
                symbol,
                namespace,
                owner,
                origin,
            });
    }
}

fn collect_pattern_names(pattern: &Pat, names: &mut Vec<String>) {
    match pattern {
        Pat::Var(Symbol::Unresolved(Path::Relative(parts))) if parts.len() == 1 => {
            if let Some(PathComponent::Name(name)) = parts.first() {
                names.push(name.clone());
            }
        }
        Pat::Tuple(patterns) | Pat::Con(_, patterns) => {
            for pattern in patterns {
                collect_pattern_names(pattern, names);
            }
        }
        Pat::Array(patterns, rest) => {
            for pattern in patterns {
                collect_pattern_names(pattern, names);
            }
            if let Some(crate::syntax::ast::PatRest::Named(Symbol::Unresolved(Path::Relative(
                parts,
            )))) = rest
            {
                if parts.len() == 1 {
                    if let Some(PathComponent::Name(name)) = parts.first() {
                        names.push(name.clone());
                    }
                }
            }
        }
        Pat::Record(fields) => {
            for (_, pattern) in fields {
                collect_pattern_names(pattern, names);
            }
        }
        _ => {}
    }
}

/// Discover and parse all child modules without compiling or evaluating them.
pub(super) fn discover_module_items(
    root: &Path,
    items: &[Item],
) -> Result<HashMap<Path, Vec<Item>>, Error> {
    let mut discovered = HashMap::new();
    discover_children(root, items, &mut discovered)?;
    Ok(discovered)
}

fn discover_children(
    parent: &Path,
    items: &[Item],
    discovered: &mut HashMap<Path, Vec<Item>>,
) -> Result<(), Error> {
    for item in items {
        let ItemBody::Decl(Decl::Mod(name, inline_items)) = &item.body else {
            continue;
        };
        let child = parent.concat(&[PathComponent::Name(name.clone())]);
        let child_items = match inline_items {
            Some(items) => items.clone(),
            None => {
                let (file, src) = load_module_src(&child)?;
                parse(&src).map_err(|e| {
                    Error::Message(format!("parse error `{}` {:?}", file.display(), e))
                })?
            }
        };
        discover_children(&child, &child_items, discovered)?;
        discovered.insert(child, child_items);
    }
    Ok(())
}
