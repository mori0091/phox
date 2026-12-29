//! Expression and pattern resolution. Type annotations and trait records are left
//! for the declaration/type resolution pass.
use std::collections::HashSet;

use super::{lookup_path, ReferenceLookup};
use crate::api::{
    DeclarationId, DeclarationIndex, DeclarationNamespace as Ns, ImportConflict, ImportIndex,
};
use crate::module::{Path, PathComponent, Symbol};
use crate::syntax::ast::{Expr, ExprBody, ImplValidationError, ItemBody, Pat, PatBody, PatRest, PatRestBody, Stmt};

/// Structural lookup failures. No compiler diagnostics are emitted by this pass.
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum ResolutionError {
    Unknown(Path),
    Conflict(Path, ImportConflict),
    Ambiguous(Path, Vec<DeclarationId>),
    /// Different namespaces overlap without a defined selection rule.
    NamespaceOverlap(Path, Vec<DeclarationId>),
    InvalidBinding(Symbol),
    DuplicateBinding(String),
    UnsupportedBlockDeclaration,
    InternalProcedureType,
    InvalidProcedureCallee,
    UnknownTraitMember { trait_name: Symbol, name: String },
    InvalidImpl { trait_name: Symbol, reason: ImplValidationError },
    UnusedTraitParameters { trait_name: String, parameters: Vec<String> },
    MissingModule(Path),
    AlreadyResolvedDeclaration,
}

struct Resolver<'a> {
    declarations: &'a DeclarationIndex,
    imports: &'a ImportIndex,
    module: &'a Path,
    scopes: Vec<HashSet<String>>,
    global_bindings: bool,
    providers: Option<Vec<DeclarationId>>,
    impl_owner: Option<Symbol>,
}

/// Resolve a copy of an expression. An error leaves the input unchanged.
/// Type annotations and trait records are preserved for the later pass.
pub fn resolve_expression(
    declarations: &DeclarationIndex,
    imports: &ImportIndex,
    module: &Path,
    expression: &Expr,
) -> Result<Expr, ResolutionError> {
    let mut resolver = Resolver {
        declarations,
        imports,
        module,
        scopes: vec![HashSet::new()],
        global_bindings: false,
        providers: None,
        impl_owner: None,
    };
    let mut expression = expression.clone();
    resolver.expr(&mut expression)?;
    Ok(expression)
}

/// Resolve an expression and retain the exact ordinary providers selected
/// during lookup, including providers reached through import routes.
pub(super) fn resolve_expression_with_providers(
    declarations: &DeclarationIndex,
    imports: &ImportIndex,
    module: &Path,
    expression: &Expr,
) -> Result<(Expr, Vec<DeclarationId>), ResolutionError> {
    let mut resolver = Resolver {
        declarations,
        imports,
        module,
        scopes: vec![HashSet::new()],
        global_bindings: false,
        providers: Some(Vec::new()),
        impl_owner: None,
    };
    let mut expression = expression.clone();
    resolver.expr(&mut expression)?;
    Ok((expression, resolver.providers.unwrap()))
}

/// An impl body can refer to its own trait's members even when the trait
/// was imported without importing the individual member names.
pub(super) fn resolve_impl_expression_with_providers(
    declarations: &DeclarationIndex,
    imports: &ImportIndex,
    module: &Path,
    owner: &Symbol,
    expression: &Expr,
) -> Result<(Expr, Vec<DeclarationId>), ResolutionError> {
    let mut resolver = Resolver {
        declarations, imports, module,
        scopes: vec![HashSet::new()],
        global_bindings: false,
        providers: Some(Vec::new()),
        impl_owner: Some(owner.clone()),
    };
    let mut expression = expression.clone();
    resolver.expr(&mut expression)?;
    Ok((expression, resolver.providers.unwrap()))
}

/// Resolve a module-level binding pattern, including constructor references.
pub(super) fn resolve_global_pattern(
    declarations: &DeclarationIndex,
    imports: &ImportIndex,
    module: &Path,
    pattern: &Pat,
) -> Result<Pat, ResolutionError> {
    let mut resolver = Resolver {
        declarations,
        imports,
        module,
        scopes: vec![HashSet::new()],
        global_bindings: true,
        providers: None,
        impl_owner: None,
    };
    let mut pattern = pattern.clone();
    resolver.pattern(&mut pattern)?;
    Ok(pattern)
}

/// Resolve a global pattern and retain constructor providers used by it.
pub(super) fn resolve_global_pattern_with_providers(
    declarations: &DeclarationIndex,
    imports: &ImportIndex,
    module: &Path,
    pattern: &Pat,
) -> Result<(Pat, Vec<DeclarationId>), ResolutionError> {
    let mut resolver = Resolver {
        declarations, imports, module,
        scopes: vec![HashSet::new()],
        global_bindings: true,
        providers: Some(Vec::new()),
        impl_owner: None,
    };
    let mut pattern = pattern.clone();
    resolver.pattern(&mut pattern)?;
    Ok((pattern, resolver.providers.unwrap()))
}

fn simple_name(path: &Path) -> Option<&str> {
    match path {
        Path::Relative(parts) => match parts.as_slice() {
            [PathComponent::Name(name)] => Some(name),
            _ => None,
        },
        _ => None,
    }
}

impl Resolver<'_> {
    fn bind(&mut self, symbol: &mut Symbol) -> Result<(), ResolutionError> {
        let name = match symbol {
            Symbol::Unresolved(path) => simple_name(path).map(str::to_owned),
            Symbol::Local(name) => Some(name.clone()),
            _ => None,
        }
        .ok_or_else(|| ResolutionError::InvalidBinding(symbol.clone()))?;
        if self.global_bindings {
            *symbol = Symbol::Unique(self.module.concat_str(&[&name]));
            return Ok(());
        }
        // Separate patterns may shadow names from an enclosing scope.
        self.scopes.last_mut().unwrap().insert(name.clone());
        *symbol = Symbol::Local(name);
        Ok(())
    }

    fn pattern(&mut self, pat: &mut Pat) -> Result<(), ResolutionError> {
        if let Some(name) = pat.repeated_binding() {
            return Err(ResolutionError::DuplicateBinding(name));
        }
        self.pattern_parts(pat)
    }

    fn pattern_parts(&mut self, pat: &mut Pat) -> Result<(), ResolutionError> {
        match &mut pat.body {
            PatBody::Wildcard | PatBody::Lit(_) => Ok(()),
            PatBody::Var(symbol) => self.bind(&mut symbol.value),
            PatBody::Con(symbol, args) => {
                self.reference(&mut symbol.value, &[Ns::ValueConstructor], false)?;
                for arg in args {
                    self.pattern_parts(arg)?;
                }
                Ok(())
            }
            PatBody::Tuple(args) => {
                for arg in args {
                    self.pattern_parts(arg)?;
                }
                Ok(())
            }
            PatBody::Record(fields) => {
                for field in fields {
                    self.pattern_parts(&mut field.pat)?;
                }
                Ok(())
            }
            PatBody::Array(args, rest) => {
                for arg in args {
                    self.pattern_parts(arg)?;
                }
                if let Some(PatRest { body: PatRestBody::Named(symbol), .. }) = rest {
                    self.bind(&mut symbol.value)?;
                }
                Ok(())
            }
        }
    }

    fn reference(
        &mut self,
        symbol: &mut Symbol,
        namespaces: &[Ns],
        lexical: bool,
    ) -> Result<(), ResolutionError> {
        let local_only = matches!(symbol, Symbol::Local(_));
        let canonical = matches!(symbol, Symbol::Unique(_)) && self.providers.is_some();
        let path = match symbol {
            Symbol::Unresolved(path) => path.clone(),
            Symbol::Unique(path) if self.providers.is_some() => path.clone(),
            Symbol::Local(name) if lexical => Path::relative(vec![name.clone()]),
            // Already canonical symbols can be supplied by desugaring.
            _ => return Ok(()),
        };
        if lexical {
            if let Some(name) = simple_name(&path) {
                if self.scopes.iter().rev().any(|scope| scope.contains(name)) {
                    *symbol = Symbol::Local(name.to_owned());
                    return Ok(());
                }
            }
        }
        if local_only {
            return Err(ResolutionError::Unknown(path));
        }
        let mut candidates = Vec::new();
        if canonical {
            // A synthesized canonical symbol already names its provider.
            // Consult active declarations directly without following imports
            // or aliases a second time.
            candidates.extend(self.declarations.ids_at_path(&path).into_iter().filter(|id| {
                self.declarations.get(id).is_some_and(|declaration| {
                    namespaces.contains(&declaration.namespace)
                        && declaration.symbol == *symbol
                })
            }));
        }
        for &namespace in namespaces {
            if canonical {
                break;
            }
            match lookup_path(
                self.declarations,
                self.imports,
                self.module,
                &path,
                namespace,
            ) {
                ReferenceLookup::NotFound => {}
                ReferenceLookup::Declaration(id) => candidates.push(id),
                ReferenceLookup::Overloads(ids) | ReferenceLookup::Candidates(ids) => {
                    candidates.extend(ids)
                }
                ReferenceLookup::Conflict(conflict) => {
                    return Err(ResolutionError::Conflict(path, conflict))
                }
            }
        }
        // The impl head brings its own trait members into scope. Keep other
        // visible members as overload candidates, and avoid duplicating IDs.
        if lexical && !canonical && namespaces.contains(&Ns::TraitMember) {
            if let (Some(name), Some(Symbol::Unique(owner_path))) =
                (simple_name(&path), &self.impl_owner)
            {
                if let Path::Absolute(parts) = owner_path {
                    if let Some((_, module)) = parts.split_last() {
                        let module = Path::Absolute(module.to_vec());
                        for id in self.declarations.ids_in_namespace(&module, Ns::TraitMember, name) {
                            if self.declarations.get(&id).is_some_and(|d| d.owner.as_ref() == self.impl_owner.as_ref())
                                && !candidates.contains(&id)
                            {
                                candidates.push(id);
                            }
                        }
                    }
                }
            }
        }
        if candidates.is_empty() {
            return Err(ResolutionError::Unknown(path));
        }
        // Ordinary symbols take precedence over a
        // trait member. Starlets sharing that exact global symbol are
        // recognized first by inference. Distinct providers across these
        // namespaces have no established selection rule.
        let namespace = |id: &DeclarationId| self.declarations.get(id).unwrap().namespace;
        let ordinary: Vec<_> = candidates
            .iter()
            .filter(|id| matches!(namespace(id), Ns::Value | Ns::ValueConstructor))
            .cloned()
            .collect();
        let starlets: Vec<_> = candidates
            .iter()
            .filter(|id| namespace(id) == Ns::Starlet)
            .cloned()
            .collect();
        let methods: Vec<_> = candidates
            .iter()
            .filter(|id| namespace(id) == Ns::TraitMember)
            .cloned()
            .collect();
        if !ordinary.is_empty() {
            if !starlets.is_empty() {
                let symbol = &self.declarations.get(&ordinary[0]).unwrap().symbol;
                if ordinary
                    .iter()
                    .chain(&starlets)
                    .all(|id| self.declarations.get(id).unwrap().symbol == *symbol)
                {
                    candidates = starlets;
                } else {
                    return Err(ResolutionError::NamespaceOverlap(path, candidates));
                }
            } else {
                candidates = ordinary;
            }
        } else if !starlets.is_empty() && !methods.is_empty() {
            return Err(ResolutionError::NamespaceOverlap(path, candidates));
        }
        let first = self.declarations.get(&candidates[0]).unwrap();
        let overloaded = matches!(first.namespace, Ns::TraitMember | Ns::Starlet)
            && candidates.iter().all(|id| namespace(id) == first.namespace);
        if candidates.len() > 1 && !overloaded {
            return Err(ResolutionError::Ambiguous(path, candidates));
        }
        if !overloaded {
            if let Some(providers) = &mut self.providers {
                providers.push(candidates[0].clone());
            }
        }
        *symbol = if overloaded {
            Symbol::WithCandidates {
                symbol: Box::new(first.symbol.clone()),
                declarations: candidates,
            }
        } else {
            first.symbol.clone()
        };
        Ok(())
    }

    fn expr(&mut self, expr: &mut Expr) -> Result<(), ResolutionError> {
        match &mut expr.body {
            ExprBody::Proc(params, body) => {
                self.scopes.push(HashSet::new());
                for pat in params {
                    self.pattern(pat)?;
                }
                self.expr(body)?;
                self.scopes.pop();
                Ok(())
            }
            ExprBody::ProcCall(callee, args) => {
                let ExprBody::Var(symbol) = &mut callee.body else {
                    return Err(ResolutionError::InvalidProcedureCallee);
                };
                self.reference(&mut symbol.value, &[Ns::Starlet], false)?;
                for arg in args {
                    self.expr(arg)?;
                }
                Ok(())
            }
            ExprBody::Lit(_)
            | ExprBody::Builtin(_)
            | ExprBody::RawTraitRecord(_)
            | ExprBody::TraitRecord(_) => Ok(()),
            ExprBody::Var(symbol) => self.reference(
                &mut symbol.value,
                &[
                    Ns::Value,
                    Ns::ValueConstructor,
                    Ns::Starlet,
                    Ns::TraitMember,
                ],
                true,
            ),
            ExprBody::Con(symbol, args) => {
                self.reference(&mut symbol.value, &[Ns::ValueConstructor], false)?;
                for arg in args {
                    self.expr(arg)?;
                }
                Ok(())
            }
            ExprBody::Abs(pat, body) => {
                self.scopes.push(HashSet::new());
                self.pattern(pat)?;
                self.expr(body)?;
                self.scopes.pop();
                Ok(())
            }
            ExprBody::Match(scrutinee, arms) => {
                self.expr(scrutinee)?;
                for arm in arms {
                    self.scopes.push(HashSet::new());
                    self.pattern(&mut arm.pat)?;
                    self.expr(&mut arm.expr)?;
                    self.scopes.pop();
                }
                Ok(())
            }
            ExprBody::Block(items) => {
                self.scopes.push(HashSet::new());
                for item in items {
                    match &mut item.body {
                        ItemBody::Stmt(Stmt::Let(pat, value)) => {
                            self.expr(value)?;
                            self.pattern(pat)?;
                        }
                        ItemBody::Stmt(Stmt::LetRec(pat, value)) => {
                            self.pattern(pat)?;
                            self.expr(value)?;
                        }
                        ItemBody::Expr(expr) => self.expr(expr)?,
                        ItemBody::Decl(_) => {
                            return Err(ResolutionError::UnsupportedBlockDeclaration)
                        }
                    }
                }
                self.scopes.pop();
                Ok(())
            }
            ExprBody::App(a, b) | ExprBody::IndexAccess(a, b) => {
                self.expr(a)?;
                self.expr(b)
            }
            ExprBody::If(cond, yes, no) => {
                self.expr(cond)?;
                self.expr(yes)?;
                self.expr(no)
            }
            ExprBody::Array(args) | ExprBody::Tuple(args) => {
                for arg in args {
                    self.expr(arg)?;
                }
                Ok(())
            }
            ExprBody::Record(fields) => {
                for field in fields {
                    self.expr(&mut field.value)?;
                }
                Ok(())
            }
            ExprBody::TupleAccess(base, _) | ExprBody::FieldAccess(base, _) => self.expr(base),
        }
    }
}
