//! Standalone resolution of discovered module trees.
use crate::source::SourceSpan;
use std::collections::HashMap;
use std::fmt;

use super::lexical::resolve_global_pattern;
use super::{NamedTrait, ResolutionError, TypeParameters, TypeResolver};
use crate::module::{Path, PathGlob};
use crate::syntax::ast::{Decl, Expr, Item, ItemBody, NamedImpl, NamedStarlet, Stmt, TypeDef};
use crate::typesys::Constraint;

/// Transitional output for the standalone name-resolution pass. The source
/// `Item` cannot represent a resolved trait definition. Other bodies reuse the
/// existing AST types. Imports remain as source declarations because their
/// bindings are already in the import index.
///
/// This is a boundary for later shadow comparison and type-phase adaptation.
/// Its final representation can be revisited when the compiler path consumes it.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ResolvedItem {
    pub span: Option<SourceSpan>,
    pub body: ResolvedItemBody,
    pub constraints: Vec<Constraint>,
}

#[derive(Clone, PartialEq, Eq)]
pub enum ResolvedItemBody {
    Module {
        name: String,
        name_span: Option<SourceSpan>,
        body_span: Option<SourceSpan>,
        items: Vec<ResolvedItem>,
    },
    Use(PathGlob),
    Type(TypeDef),
    Trait(NamedTrait),
    Impl(NamedImpl),
    Starlet(NamedStarlet),
    Stmt(Stmt),
    Expr(Expr),
}

impl fmt::Debug for ResolvedItemBody {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Module { name, items, .. } => f.debug_struct("Module")
                .field("name", name).field("items", items).finish(),
            Self::Use(value) => f.debug_tuple("Use").field(value).finish(),
            Self::Type(value) => f.debug_tuple("Type").field(value).finish(),
            Self::Trait(value) => f.debug_tuple("Trait").field(value).finish(),
            Self::Impl(value) => f.debug_tuple("Impl").field(value).finish(),
            Self::Starlet(value) => f.debug_tuple("Starlet").field(value).finish(),
            Self::Stmt(value) => f.debug_tuple("Stmt").field(value).finish(),
            Self::Expr(value) => f.debug_tuple("Expr").field(value).finish(),
        }
    }
}

impl TypeResolver<'_> {
    /// Resolve a parsed module and its children using previously built indexes.
    /// `modules` supplies discovered items for file-backed modules. Inline
    /// modules use their source items. No files are loaded or code executed.
    pub fn resolve_module_tree(
        &mut self,
        items: &[Item],
        modules: &HashMap<Path, Vec<Item>>,
    ) -> Result<Vec<ResolvedItem>, ResolutionError> {
        items
            .iter()
            .map(|item| {
                let body = match &item.body {
                    ItemBody::Decl(decl) => match decl {
                        Decl::Mod(module) => {
                            let path = self.module.concat_str(&[&module.name]);
                            let child_items = match &module.items {
                                Some(items) => items,
                                None => modules
                                    .get(&path)
                                    .ok_or_else(|| ResolutionError::MissingModule(path.clone()))?,
                            };
                            let mut child = TypeResolver {
                                declarations: self.declarations,
                                imports: self.imports,
                                module: &path,
                                types: &mut *self.types,
                                additional_providers: Default::default(),
                            };
                            ResolvedItemBody::Module {
                                name: module.name.clone(),
                                name_span: module.name_span,
                                body_span: module.body_span,
                                items: child.resolve_module_tree(child_items, modules)?,
                            }
                        }
                        Decl::Use(path) => ResolvedItemBody::Use(path.clone()),
                        Decl::RawType(raw) => {
                            ResolvedItemBody::Type(self.resolve_type_definition(raw)?)
                        }
                        Decl::Trait(raw) => {
                            ResolvedItemBody::Trait(self.resolve_trait_definition(raw)?)
                        }
                        Decl::RawImpl(raw) => ResolvedItemBody::Impl(self.resolve_impl(raw)?),
                        Decl::RawStarlet(raw) => {
                            ResolvedItemBody::Starlet(self.resolve_starlet(raw)?)
                        }
                        Decl::NamedType(_)
                        | Decl::NamedImpl(_)
                        | Decl::SchImpl(_)
                        | Decl::NamedStarlet(_)
                        | Decl::SchStarlet(_) => {
                            return Err(ResolutionError::AlreadyResolvedDeclaration);
                        }
                    },
                    ItemBody::Stmt(stmt) => {
                        let pattern = |pat| {
                            resolve_global_pattern(
                                self.declarations,
                                self.imports,
                                self.module,
                                pat,
                            )
                        };
                        let mut params = TypeParameters::new();
                        let stmt = match stmt {
                            Stmt::Let(pat, expr) => {
                                let expr = self.resolve_expression(expr, &mut params)?;
                                Stmt::Let(pattern(pat)?, Box::new(expr))
                            }
                            Stmt::LetRec(pat, expr) => {
                                let pat = pattern(pat)?;
                                Stmt::LetRec(
                                    pat,
                                    Box::new(self.resolve_expression(expr, &mut params)?),
                                )
                            }
                        };
                        ResolvedItemBody::Stmt(stmt)
                    }
                    ItemBody::Expr(expr) => ResolvedItemBody::Expr(
                        self.resolve_expression(expr, &mut TypeParameters::new())?,
                    ),
                };
                Ok(ResolvedItem {
                    span: item.span,
                    body,
                    constraints: item.constraints.clone(),
                })
            })
            .collect()
    }
}
