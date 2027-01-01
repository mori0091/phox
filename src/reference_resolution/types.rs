//! Type expressions and declaration bodies for the standalone resolution pass.
use crate::source::SourceSpan;
use indexmap::IndexMap;
use std::cell::RefCell;

use super::lexical::{resolve_expression_with_providers, resolve_global_pattern_with_providers, resolve_impl_expression_with_providers};
use super::{lookup_path, resolve_expression, ReferenceLookup, ResolutionError};
use crate::api::DeclarationId;
use crate::api::{DeclarationIndex, DeclarationNamespace as Ns, ImportIndex};
use crate::module::{Path, Symbol};
use crate::syntax::ast::{
    Expr, ExprBody, ImplValidationError, Item, ItemBody, NamedImpl, NamedImplMember, NamedStarlet, RawImpl,
    RawStarlet, RawTrait, RawTraitHead, RawType, RawTypeBody, RawTypeDef, RawVariantBody, Stmt,
    ResolvedTraitHead, TypeAnnotationBody, TypeDef, TypeParam, Variant, VariantArg, VariantBody,
};
use crate::typesys::{TraitHead, Type, TypeContext, TypeExpr, TypeVarId};

/// Names in one type-variable scope. IDs must have been allocated by the
/// `TypeContext` supplied to the resolver. Start a new map for each independent
/// declaration or top-level expression.
pub type TypeParameters = IndexMap<String, TypeVarId>;

/// A trait definition with resolved member types. Member ownership is the
/// enclosing trait's name.
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct NamedTrait {
    pub name: Symbol,
    pub name_span: Option<SourceSpan>,
    pub params: Vec<TypeParam>,
    pub members: Vec<NamedTraitMember>,
}

impl std::fmt::Debug for NamedTrait {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("NamedTrait")
            .field("name", &self.name)
            .field("params", &self.params)
            .field("members", &self.members)
            .finish()
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct NamedTraitMember {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub name: Symbol,
    pub ty: Type,
    pub ty_span: Option<SourceSpan>,
}

impl std::fmt::Debug for NamedTraitMember {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Debug::fmt(&(&self.name, &self.ty), f)
    }
}

/// The type context is used only to allocate fresh variable IDs. A later type
/// pass must use the same context, or explicitly remap all IDs into its own
/// context before using the resolved AST. Independently created or cloned
/// contexts can allocate overlapping IDs.
pub struct TypeResolver<'a> {
    pub(super) declarations: &'a DeclarationIndex,
    pub(super) imports: &'a ImportIndex,
    pub(super) module: &'a Path,
    pub(super) types: &'a mut TypeContext,
    pub(super) additional_providers: RefCell<Vec<DeclarationId>>,
}

impl<'a> TypeResolver<'a> {
    pub fn new(
        declarations: &'a DeclarationIndex,
        imports: &'a ImportIndex,
        module: &'a Path,
        types: &'a mut TypeContext,
    ) -> Self {
        Self {
            declarations,
            imports,
            module,
            types,
            additional_providers: RefCell::default(),
        }
    }

    pub(crate) fn take_additional_providers(&self) -> Vec<DeclarationId> {
        self.additional_providers.take()
    }

    fn declared_symbol(&self, name: &str) -> Symbol {
        Symbol::Unique(self.module.concat_str(&[name]))
    }

    fn name_in(&self, symbol: &Symbol, namespace: Ns) -> Result<Symbol, ResolutionError> {
        let path = match symbol {
            Symbol::Unresolved(path) => path,
            Symbol::Unique(_) => return Ok(symbol.clone()),
            _ => return Err(ResolutionError::InvalidBinding(symbol.clone())),
        };
        match lookup_path(
            self.declarations,
            self.imports,
            self.module,
            path,
            namespace,
        ) {
            ReferenceLookup::NotFound => Err(ResolutionError::Unknown(path.clone())),
            ReferenceLookup::Conflict(conflict) => {
                Err(ResolutionError::Conflict(path.clone(), conflict))
            }
            ReferenceLookup::Declaration(id) => {
                if matches!(namespace, Ns::TypeConstructor | Ns::Trait) {
                    self.additional_providers.borrow_mut().push(id.clone());
                }
                Ok(self.declarations.get(&id).unwrap().symbol.clone())
            }
            ReferenceLookup::Overloads(ids) | ReferenceLookup::Candidates(ids) => {
                Err(ResolutionError::Ambiguous(path.clone(), ids))
            }
        }
    }

    pub fn resolve_type(
        &mut self,
        raw: &RawType,
        params: &mut TypeParameters,
    ) -> Result<Type, ResolutionError> {
        Ok(match &raw.body {
            RawTypeBody::VarName(name) => {
                let id = *params
                    .entry(name.value.clone())
                    .or_insert_with(|| self.types.fresh_var_id());
                Type::Var(id)
            }
            RawTypeBody::ConName(symbol) => Type::Con(self.name_in(&symbol.value, Ns::TypeConstructor)?),
            RawTypeBody::App(a, b) => Type::app(
                TypeExpr::Ty(self.resolve_type(a, params)?),
                TypeExpr::Ty(self.resolve_type(b, params)?),
            ),
            RawTypeBody::Fun(a, b) => {
                Type::fun(self.resolve_type(a, params)?, self.resolve_type(b, params)?)
            }
            RawTypeBody::Proc(..) => return Err(ResolutionError::InternalProcedureType),
            RawTypeBody::Array(t) => Type::array(self.resolve_type(t, params)?),
            RawTypeBody::Tuple(ts) => Type::Tuple(
                ts.iter()
                    .map(|t| self.resolve_type(t, params))
                    .collect::<Result<_, _>>()?,
            ),
            RawTypeBody::Record(fields) => Type::Record(
                fields
                    .iter()
                    .map(|field| Ok((field.name.clone(), self.resolve_type(&field.ty, params)?)))
                    .collect::<Result<_, ResolutionError>>()?,
            ),
        })
    }

    pub fn resolve_head(
        &mut self,
        raw: &RawTraitHead,
        params: &mut TypeParameters,
    ) -> Result<ResolvedTraitHead, ResolutionError> {
        let name = self.name_in(&raw.name, Ns::Trait)?;
        let (params, arg_spans) = raw.params.iter()
            .map(|ty| Ok((self.resolve_type(ty, params)?, ty.span)))
            .collect::<Result<Vec<_>, ResolutionError>>()?
            .into_iter()
            .unzip();
        Ok(ResolvedTraitHead {
            span: raw.span,
            name_span: raw.name_span,
            head: TraitHead { name, params },
            arg_spans,
        })
    }

    fn declared_params(&mut self, names: &[String]) -> (Vec<TypeVarId>, TypeParameters) {
        let mut ids = Vec::new();
        let mut params = TypeParameters::new();
        for name in names {
            let id = self.types.fresh_var_id();
            ids.push(id);
            params.insert(name.clone(), id);
        }
        (ids, params)
    }

    pub fn resolve_type_definition(
        &mut self,
        raw: &RawTypeDef,
    ) -> Result<TypeDef, ResolutionError> {
        let names: Vec<_> = raw.params.iter().map(|param| param.name.clone()).collect();
        let (ids, params) = self.declared_params(&names);
        let mut variants = Vec::new();
        for variant in &raw.variants {
            let body = match &variant.body {
                RawVariantBody::Unit(name) => VariantBody::Unit(self.declared_symbol(name)),
                RawVariantBody::Tuple(name, types) => {
                    let mut args = Vec::new();
                    for ty in types {
                        // Use the declared parameter scope for each variant.
                        args.push(VariantArg {
                            ty: self.resolve_type(ty, &mut params.clone())?,
                            span: ty.span,
                        });
                    }
                    VariantBody::Tuple(self.declared_symbol(name), args)
                }
            };
            variants.push(Variant {
                span: variant.span,
                name_span: variant.name_span,
                body,
            });
        }
        Ok(TypeDef {
            name: self.declared_symbol(&raw.name),
            name_span: raw.name_span,
            params: ids.into_iter().zip(&raw.params)
                .map(|(id, param)| TypeParam { id, span: param.span }).collect(),
            variants,
        })
    }

    pub fn resolve_trait_definition(
        &mut self,
        raw: &RawTrait,
    ) -> Result<NamedTrait, ResolutionError> {
        let parameters = raw.missing_parameters();
        if !parameters.is_empty() {
            return Err(ResolutionError::UnusedTraitParameters {
                trait_name: raw.name.clone(),
                parameters,
            });
        }
        let names: Vec<_> = raw.params.iter().map(|param| param.name.clone()).collect();
        let (ids, params) = self.declared_params(&names);
        let mut members = Vec::new();
        for member in &raw.members {
            members.push(NamedTraitMember {
                span: member.span,
                name_span: member.name_span,
                name: Symbol::Method(member.name.clone()),
                ty: self.resolve_type(&member.ty, &mut params.clone())?,
                ty_span: member.ty.span,
            });
        }
        Ok(NamedTrait {
            name: self.declared_symbol(&raw.name),
            name_span: raw.name_span,
            params: ids.into_iter().zip(&raw.params)
                .map(|(id, param)| TypeParam { id, span: param.span }).collect(),
            members,
        })
    }

    pub fn resolve_impl(&mut self, raw: &RawImpl) -> Result<NamedImpl, ResolutionError> {
        self.resolve_impl_inner(raw, false)
    }

    pub(crate) fn resolve_impl_with_providers(&mut self, raw: &RawImpl) -> Result<NamedImpl, ResolutionError> {
        self.resolve_impl_inner(raw, true)
    }

    fn resolve_impl_inner(&mut self, raw: &RawImpl, collect: bool) -> Result<NamedImpl, ResolutionError> {
        let mut params = TypeParameters::new();
        let head = self.resolve_head(&raw.head, &mut params)?;
        let trait_name = &head.head.name;
        let (arity, expected) = self.declarations.trait_signature(trait_name)
            .ok_or_else(|| ResolutionError::InvalidBinding(trait_name.clone()))?;
        raw.validate_signature(arity, expected).map_err(|reason| match reason {
            ImplValidationError::UnknownMember(name) => ResolutionError::UnknownTraitMember {
                trait_name: trait_name.clone(), name,
            },
            reason => ResolutionError::InvalidImpl { trait_name: trait_name.clone(), reason },
        })?;
        let mut members = Vec::new();
        for member in &raw.members {
            let expr = if collect {
                let (mut expr, providers) = resolve_impl_expression_with_providers(
                    self.declarations, self.imports, self.module, trait_name, &member.expr)?;
                self.expression_types(&mut expr, &mut params)?;
                self.additional_providers.borrow_mut().extend(providers);
                expr
            } else {
                let (mut expr, _) = resolve_impl_expression_with_providers(
                    self.declarations, self.imports, self.module, trait_name, &member.expr)?;
                self.expression_types(&mut expr, &mut params)?;
                expr
            };
            members.push(NamedImplMember {
                span: member.span,
                name_span: member.name_span,
                name: Symbol::Method(member.name.clone()),
                expr,
            });
        }
        Ok(NamedImpl { head, members })
    }

    pub fn resolve_starlet(&mut self, raw: &RawStarlet) -> Result<NamedStarlet, ResolutionError> {
        Ok(NamedStarlet {
            name: self.declared_symbol(&raw.name),
            name_span: raw.name_span,
            expr: self.resolve_expression(&raw.expr, &mut TypeParameters::new())?,
        })
    }

    pub(crate) fn resolve_starlet_with_providers(
        &mut self, raw: &RawStarlet,
    ) -> Result<NamedStarlet, ResolutionError> {
        let (expr, providers) = self.resolve_expression_with_providers(&raw.expr)?;
        self.additional_providers.borrow_mut().extend(providers);
        Ok(NamedStarlet { name: self.declared_symbol(&raw.name), name_span: raw.name_span, expr })
    }

    pub(crate) fn resolve_expression_with_providers(
        &mut self,
        expr: &Expr,
    ) -> Result<(Expr, Vec<DeclarationId>), ResolutionError> {
        let (mut expr, providers) =
            resolve_expression_with_providers(self.declarations, self.imports, self.module, expr)?;
        self.expression_types(&mut expr, &mut TypeParameters::new())?;
        Ok((expr, providers))
    }

    /// Resolve an ordinary item while retaining the providers selected by
    /// lexical lookup.
    pub(crate) fn resolve_ordinary_item_with_providers(
        &mut self,
        item: &Item,
    ) -> Result<(Item, Vec<DeclarationId>), ResolutionError> {
        let (body, providers) = match &item.body {
            ItemBody::Stmt(Stmt::Let(pat, expr)) => {
                let (expr, providers) = self.resolve_expression_with_providers(expr)?;
                let (pat, pattern_providers) = resolve_global_pattern_with_providers(
                    self.declarations, self.imports, self.module, pat)?;
                let mut providers = providers;
                providers.extend(pattern_providers);
                (ItemBody::Stmt(Stmt::Let(pat, Box::new(expr))), providers)
            }
            ItemBody::Stmt(Stmt::LetRec(pat, expr)) => {
                let (pat, mut providers) = resolve_global_pattern_with_providers(
                    self.declarations, self.imports, self.module, pat)?;
                let (expr, expr_providers) = self.resolve_expression_with_providers(expr)?;
                providers.extend(expr_providers);
                (ItemBody::Stmt(Stmt::LetRec(pat, Box::new(expr))), providers)
            }
            ItemBody::Expr(expr) => {
                let (expr, providers) = self.resolve_expression_with_providers(expr)?;
                (ItemBody::Expr(expr), providers)
            }
            _ => return Err(ResolutionError::UnsupportedBlockDeclaration),
        };
        let mut providers = providers;
        providers.extend(self.take_additional_providers());
        Ok((
            Item {
                span: item.span,
                body,
                constraints: item.constraints.clone(),
            },
            providers,
        ))
    }

    /// Resolve lexical references, annotations and trait records in a copy.
    /// The map is shared through nested scopes and updated with new variables.
    /// For an impl it is also shared with the head and all member expressions.
    pub fn resolve_expression(
        &mut self,
        expr: &Expr,
        params: &mut TypeParameters,
    ) -> Result<Expr, ResolutionError> {
        let mut expr = resolve_expression(self.declarations, self.imports, self.module, expr)?;
        self.expression_types(&mut expr, params)?;
        Ok(expr)
    }

    fn expression_types(
        &mut self,
        expr: &mut Expr,
        params: &mut TypeParameters,
    ) -> Result<(), ResolutionError> {
        if let Some(annotation) = &mut expr.ty_annotated {
            if let TypeAnnotationBody::Raw(raw) = &annotation.body {
                annotation.body = TypeAnnotationBody::Named(self.resolve_type(raw, params)?);
            }
        }
        match &mut expr.body {
            ExprBody::ProcCall(callee, args) => {
                self.expression_types(callee, params)?;
                for arg in args {
                    self.expression_types(arg, params)?;
                }
            }
            ExprBody::RawTraitRecord(raw) => {
                expr.body = ExprBody::TraitRecord(self.resolve_head(raw, params)?);
            }
            ExprBody::Abs(_, body)
            | ExprBody::Proc(_, body)
            | ExprBody::TupleAccess(body, _)
            | ExprBody::FieldAccess(body, _) => {
                self.expression_types(body, params)?;
            }
            ExprBody::App(a, b) | ExprBody::IndexAccess(a, b) => {
                self.expression_types(a, params)?;
                self.expression_types(b, params)?;
            }
            ExprBody::If(a, b, c) => {
                self.expression_types(a, params)?;
                self.expression_types(b, params)?;
                self.expression_types(c, params)?;
            }
            ExprBody::Match(value, arms) => {
                self.expression_types(value, params)?;
                for arm in arms {
                    self.expression_types(&mut arm.expr, params)?;
                }
            }
            ExprBody::Block(items) => {
                for item in items {
                    match &mut item.body {
                        ItemBody::Stmt(Stmt::Let(_, e) | Stmt::LetRec(_, e)) => {
                            self.expression_types(e, params)?
                        }
                        ItemBody::Expr(e) => self.expression_types(e, params)?,
                        ItemBody::Decl(_) => {
                            return Err(ResolutionError::UnsupportedBlockDeclaration)
                        }
                    }
                }
            }
            ExprBody::Con(_, args) | ExprBody::Array(args) | ExprBody::Tuple(args) => {
                for arg in args {
                    self.expression_types(arg, params)?;
                }
            }
            ExprBody::Record(fields) => {
                for field in fields {
                    self.expression_types(&mut field.value, params)?;
                }
            }
            ExprBody::Lit(_)
            | ExprBody::Builtin(_)
            | ExprBody::Var(_)
            | ExprBody::TraitRecord(_) => {}
        }
        Ok(())
    }
}
