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
