use std::collections::HashMap;
use std::fmt;

use super::{visit_source_declarations, DeclarationNamespace};
use crate::module::{Path, Symbol};
use crate::syntax::ast::{Decl, Item, ItemBody, ModuleDecl, Stmt};

/// A zero based source item position and, for constructors and trait members,
/// a position within that declaration.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct DeclarationSite {
    pub item: usize,
    pub part: Option<usize>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum DeclarationConflictKind {
    Module,
    Declaration(DeclarationNamespace),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct DeclarationConflict {
    pub module: Path,
    pub name: String,
    pub kind: DeclarationConflictKind,
    pub owner: Option<Symbol>,
    pub first: DeclarationSite,
    pub second: DeclarationSite,
}

impl fmt::Display for DeclarationConflict {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let site = |position: DeclarationSite| match position.part {
            Some(part) => format!("item {}, entry {}", position.item + 1, part + 1),
            None => format!("item {}", position.item + 1),
        };
        write!(
            f,
            "duplicate {:?} `{}` in {} ({} and {})",
            self.kind,
            self.name,
            self.module,
            site(self.first),
            site(self.second)
        )?;
        if let Some(owner) = &self.owner {
            write!(f, " in trait {}", owner.qual())?;
        }
        Ok(())
    }
}

impl std::error::Error for DeclarationConflict {}

/// Check one source input and its inline modules. File backed modules can be
/// checked with the same function immediately after parsing during discovery.
/// Previous REPL inputs are deliberately outside this check.
pub fn validate_module_declarations(
    module: &Path,
    items: &[Item],
) -> Result<(), DeclarationConflict> {
    let mut modules = HashMap::new();
    let mut declarations = HashMap::new();
    for (item_index, item) in items.iter().enumerate() {
        let site = DeclarationSite {
            item: item_index,
            part: None,
        };
        if let ItemBody::Stmt(Stmt::Let(pattern, _) | Stmt::LetRec(pattern, _)) = &item.body {
            if let Some(name) = pattern.repeated_binding() {
                return Err(DeclarationConflict {
                    module: module.clone(),
                    name,
                    kind: DeclarationConflictKind::Declaration(DeclarationNamespace::Value),
                    owner: None,
                    first: site,
                    second: site,
                });
            }
        }
        if let ItemBody::Decl(Decl::Mod(ModuleDecl { name, .. })) = &item.body {
            if let Some(first) = modules.insert(name.clone(), site) {
                return Err(DeclarationConflict {
                    module: module.clone(),
                    name: name.clone(),
                    kind: DeclarationConflictKind::Module,
                    owner: None,
                    first,
                    second: site,
                });
            }
        }

        let mut conflict = None;
        visit_source_declarations(module, item, |declaration, part| {
            if conflict.is_some() || declaration.namespace == DeclarationNamespace::Starlet {
                // Starlet overloads are checked by the type phase.
                return;
            }
            let site = DeclarationSite {
                item: item_index,
                part,
            };
            let key = (
                declaration.namespace,
                declaration.name.clone(),
                declaration.owner.clone(),
            );
            if let Some(&first) = declarations.get(&key) {
                conflict = Some(DeclarationConflict {
                    module: module.clone(),
                    name: declaration.name,
                    kind: DeclarationConflictKind::Declaration(declaration.namespace),
                    owner: declaration.owner,
                    first,
                    second: site,
                });
            } else {
                declarations.insert(key, site);
            }
        });
        if let Some(conflict) = conflict {
            return Err(conflict);
        }
    }
    for item in items {
        if let ItemBody::Decl(Decl::Mod(ModuleDecl { name, items: Some(children), .. })) = &item.body {
            validate_module_declarations(&module.concat_str(&[name]), children)?;
        }
    }
    Ok(())
}
