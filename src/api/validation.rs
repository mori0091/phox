//! Validate and annotate parser-equivalent ASTs before compilation mutates the engine.
use std::collections::{HashMap, HashSet};

use crate::coreir::PROCEDURE_ARG_PREFIX;
use crate::error::Error;
use crate::module::{Path, PathComponent, Symbol};
use crate::reference_resolution::ResolutionError;
use crate::syntax::ast::*;
use crate::syntax::{lexer::Lexer, token::Token};

use super::compilation::{resolution_error, visit_expression_children};

#[derive(Clone, Copy)]
enum Context {
    Ordinary,
    Procedure,
}

struct Validator;

/// Analyze exactly the ASTs that will be compiled. Each module starts in the
/// ordinary context, regardless of where its declaration was discovered.
pub(super) fn analyze_submission(
    root: &mut [Item],
    discovered: &mut HashMap<Path, Vec<Item>>,
) -> Result<(), Error> {
    let mut validator = Validator;
    validator.module(root)?;
    let mut children: Vec<_> = discovered.iter_mut().collect();
    children.sort_unstable_by(|(left, _), (right, _)| left.cmp(right));
    for (_, items) in children {
        validator.module(items)?;
    }
    Ok(())
}

/// Build the internal call only after validating the supplied procedure body.
pub(super) fn prepare_host_entry(body: Expr) -> Result<Item, Error> {
    let block = if matches!(body.body, ExprBody::Block(_)) {
        body
    } else {
        Expr::block(vec![Item::expr(body)])
    };
    let mut callee = Expr::proc(vec![], block);
    Validator.procedure(&mut callee)?;
    let mut call = Expr::proc_call(callee, vec![]);
    call.purity = Some(Purity::Impure);
    Ok(Item::expr(call))
}

impl Validator {
    fn module(&mut self, items: &mut [Item]) -> Result<(), Error> {
        for item in items {
            if let ItemBody::Decl(decl) = &mut item.body {
                validate_constraints(&item.constraints)?;
                self.declaration(decl)?;
            } else {
                self.local_item(item, Context::Ordinary)?;
            }
        }
        Ok(())
    }

    fn declaration(&mut self, decl: &mut Decl) -> Result<(), Error> {
        match decl {
            // Discovery supplies the actual child ASTs separately.
            Decl::Mod(module) => ordinary_name(&module.name),
            Decl::Use(glob) => {
                for (alias, path) in glob.flatten() {
                    let procedure = match path.last() {
                        Some(PathComponent::Name(name)) if procedure_shaped(name) => {
                            procedure_name(name)?;
                            true
                        }
                        _ => false,
                    };
                    if let Some(parent) = path.parent() {
                        ordinary_path(&parent)?;
                    }
                    if procedure != procedure_shaped(&alias) {
                        return Err(Error::InvalidAst(
                            "a procedure import and its alias must both name procedures",
                        ));
                    }
                    if procedure {
                        procedure_name(&alias)?;
                    }
                }
                Ok(())
            }
            Decl::RawStarlet(raw) => {
                if procedure_shaped(&raw.name) {
                    procedure_name(&raw.name)?;
                    self.procedure(&mut raw.expr)
                } else {
                    self.expression(&mut raw.expr, Context::Ordinary)
                        .map(|_| ())
                }
            }
            Decl::RawImpl(raw) => {
                ordinary_symbol(&raw.head.name)?;
                raw.head.params.iter().try_for_each(raw_type)?;
                for member in &mut raw.members {
                    ordinary_name(&member.name)?;
                    self.expression(&mut member.expr, Context::Ordinary)?;
                }
                Ok(())
            }
            Decl::Trait(raw) => {
                ordinary_name(&raw.name)?;
                raw.params.iter().try_for_each(|param| ordinary_name(&param.name))?;
                for member in &raw.members {
                    ordinary_name(&member.name)?;
                    raw_type(&member.ty)?;
                }
                Ok(())
            }
            Decl::RawType(raw) => {
                ordinary_name(&raw.name)?;
                raw.params.iter().try_for_each(|param| ordinary_name(&param.name))?;
                for variant in &raw.variants {
                    match &variant.body {
                        RawVariantBody::Unit(name) => ordinary_name(name)?,
                        RawVariantBody::Tuple(name, types) => {
                            ordinary_name(name)?;
                            types.iter().try_for_each(raw_type)?;
                        }
                    }
                }
                Ok(())
            }
            Decl::NamedType(_)
            | Decl::NamedImpl(_)
            | Decl::SchImpl(_)
            | Decl::NamedStarlet(_)
            | Decl::SchStarlet(_) => {
                Err(Error::InvalidAst("submission requires source declarations"))
            }
        }
    }

    fn procedure(&mut self, expr: &mut Expr) -> Result<(), Error> {
        validate_expr_metadata(expr)?;
        if expr.ty_annotated.is_some() {
            return Err(Error::InvalidAst(
                "a procedure definition cannot have a value type annotation",
            ));
        }
        let ExprBody::Proc(params, body) = &mut expr.body else {
            return Err(Error::InvalidAst(
                "a procedure name in *let requires a proc definition",
            ));
        };
        if !matches!(body.body, ExprBody::Block(_)) {
            return Err(Error::InvalidAst(
                "a procedure definition requires a block body",
            ));
        }
        let mut bindings = HashSet::new();
        for param in params {
            pattern(param)?;
            let mut repeated = None;
            param.visit_bindings(&mut |symbol| {
                if let Some(name) = binding_name(symbol) {
                    if !bindings.insert(name.to_owned()) && repeated.is_none() {
                        repeated = Some(name.to_owned());
                    }
                }
            });
            if let Some(name) = repeated {
                return Err(Error::DuplicatePatternBinding(name));
            }
        }
        self.expression(body, Context::Procedure)?;
        // The definition wrapper is not an evaluated expression.
        expr.purity = None;
        Ok(())
    }

    fn local_item(&mut self, item: &mut Item, context: Context) -> Result<Purity, Error> {
        validate_constraints(&item.constraints)?;
        match &mut item.body {
            ItemBody::Expr(expr) => self.expression(expr, context),
            ItemBody::Stmt(Stmt::Let(pat, expr) | Stmt::LetRec(pat, expr)) => {
                pattern(pat)?;
                self.expression(expr, context)
            }
            ItemBody::Decl(_) => Err(resolution_error(
                ResolutionError::UnsupportedBlockDeclaration,
            )),
        }
    }

    fn expression(&mut self, expr: &mut Expr, context: Context) -> Result<Purity, Error> {
        validate_expr_metadata(expr)?;
        let mut purity = Purity::Pure;
        match &mut expr.body {
            ExprBody::Proc(..) => {
                return Err(Error::InvalidAst(
                    "proc definitions require a module-level *let with a procedure name",
                ))
            }
            ExprBody::ProcCall(callee, args) => {
                validate_callee(callee)?;
                if matches!(context, Context::Ordinary) {
                    return Err(Error::InvalidAst("procedure calls are allowed only in a procedure body, outside ordinary lambdas"));
                }
                for arg in args {
                    self.expression(arg, context)?;
                }
                purity = Purity::Impure;
            }
            ExprBody::Abs(pat, body) => {
                pattern(pat)?;
                self.expression(body, Context::Ordinary)?;
            }
            ExprBody::Block(items) => {
                for item in items {
                    include(&mut purity, self.local_item(item, context)?);
                }
            }
            _ => {
                validate_expression_parts(&expr.body)?;
                visit_expression_children(expr, |child| {
                    include(&mut purity, self.expression(child, context)?);
                    Ok(())
                })?;
            }
        }
        expr.purity = Some(purity);
        Ok(purity)
    }
}

fn include(purity: &mut Purity, child: Purity) {
    if child == Purity::Impure {
        *purity = Purity::Impure;
    }
}

fn validate_constraints(constraints: &[crate::typesys::Constraint]) -> Result<(), Error> {
    if !constraints.is_empty() {
        return Err(Error::InvalidAst(
            "submission cannot contain inferred item constraints",
        ));
    }
    Ok(())
}

fn validate_expr_metadata(expr: &Expr) -> Result<(), Error> {
    // Parser-equivalent inputs have neither inferred types nor selections.
    // Rejecting these fields also rejects any internal Proc types nested in them.
    if expr.ty.is_some() || expr.overload.is_some() {
        return Err(Error::InvalidAst(
            "submission cannot contain inferred expression types or overload selections",
        ));
    }
    match expr.ty_annotated.as_ref().map(|annotation| &annotation.body) {
        Some(TypeAnnotationBody::Raw(ty)) => raw_type(ty),
        Some(TypeAnnotationBody::Named(_)) => Err(Error::InvalidAst(
            "submission requires source type annotations",
        )),
        None => Ok(()),
    }
}

fn validate_expression_parts(body: &ExprBody) -> Result<(), Error> {
    match body {
        ExprBody::Var(symbol) | ExprBody::Con(symbol, _) => ordinary_symbol(&symbol.value),
        ExprBody::Match(_, arms) => arms.iter().try_for_each(|arm| pattern(&arm.pat)),
        ExprBody::RawTraitRecord(head) => {
            ordinary_symbol(&head.name)?;
            head.params.iter().try_for_each(raw_type)
        }
        ExprBody::TraitRecord(_) => Err(Error::InvalidAst(
            "submission requires source trait records",
        )),
        ExprBody::FieldAccess(_, field) => ordinary_name(&field.name),
        ExprBody::Record(fields) => fields
            .iter()
            .try_for_each(|field| ordinary_name(&field.name)),
        _ => Ok(()),
    }
}

fn raw_type(ty: &RawType) -> Result<(), Error> {
    match &ty.body {
        RawTypeBody::Proc(..) => Err(Error::InvalidAst(
            "internal procedure types are not allowed in source types",
        )),
        RawTypeBody::VarName(name) => ordinary_name(&name.value),
        RawTypeBody::ConName(symbol) => ordinary_symbol(&symbol.value),
        RawTypeBody::App(a, b) | RawTypeBody::Fun(a, b) => {
            raw_type(a)?;
            raw_type(b)
        }
        RawTypeBody::Array(ty) => raw_type(ty),
        RawTypeBody::Tuple(types) => types.iter().try_for_each(raw_type),
        RawTypeBody::Record(fields) => {
            for field in fields {
                ordinary_name(&field.name)?;
                raw_type(&field.ty)?;
            }
            Ok(())
        }
    }
}

fn pattern(pat: &Pat) -> Result<(), Error> {
    match &pat.body {
        PatBody::Var(symbol) => binding(&symbol.value),
        PatBody::Con(symbol, args) => {
            ordinary_symbol(&symbol.value)?;
            args.iter().try_for_each(pattern)
        }
        PatBody::Tuple(args) => args.iter().try_for_each(pattern),
        PatBody::Array(args, rest) => {
            args.iter().try_for_each(pattern)?;
            if let Some(PatRest { body: PatRestBody::Named(symbol), .. }) = rest {
                binding(&symbol.value)?;
            }
            Ok(())
        }
        PatBody::Record(fields) => {
            for field in fields {
                ordinary_name(&field.name)?;
                pattern(&field.pat)?;
            }
            Ok(())
        }
        PatBody::Lit(_) | PatBody::Wildcard => Ok(()),
    }
}

fn binding(symbol: &Symbol) -> Result<(), Error> {
    ordinary_symbol(symbol)?;
    match symbol {
        Symbol::Local(_) => Ok(()),
        Symbol::Unresolved(Path::Relative(parts))
            if matches!(parts.as_slice(), [PathComponent::Name(_)]) =>
        {
            Ok(())
        }
        _ => Err(Error::InvalidAst("a binding pattern requires a local name")),
    }
}

fn validate_callee(callee: &mut Expr) -> Result<(), Error> {
    validate_expr_metadata(callee)?;
    if callee.ty_annotated.is_some() {
        return Err(Error::InvalidAst(
            "a procedure callee cannot have a value type annotation",
        ));
    }
    let ExprBody::Var(NameOccurrence { value: Symbol::Unresolved(path), .. }) = &callee.body else {
        return Err(Error::InvalidAst(
            "a procedure call requires a procedure name as its callee",
        ));
    };
    let parts = match path {
        Path::Absolute(parts) | Path::Relative(parts) => parts,
    };
    let Some((PathComponent::Name(name), modules)) = parts.split_last() else {
        return Err(Error::InvalidAst(
            "a procedure call requires a procedure name as its callee",
        ));
    };
    procedure_name(name)?;
    for component in modules {
        match component {
            PathComponent::Name(module) => ordinary_name(module)?,
            PathComponent::Wildcard => {
                return Err(Error::InvalidAst("a callee path cannot contain a wildcard"))
            }
        }
    }
    // The callee is a name, not a first-class expression to evaluate.
    callee.purity = None;
    Ok(())
}

// IdentOps can produce names such as !! and +!, so a trailing ! alone
// cannot distinguish procedure names from ordinary operators.
fn procedure_shaped(name: &str) -> bool {
    name.starts_with(|ch: char| ch == '_' || ch.is_ascii_lowercase()) && name.ends_with('!')
}

fn procedure_name(name: &str) -> Result<(), Error> {
    if matches!(Lexer::new(name).next(), Some(Ok((0, Token::ProcIdent(_), end))) if end == name.len())
    {
        Ok(())
    } else {
        Err(Error::InvalidAst(
            "expected a procedure identifier ending in !",
        ))
    }
}

fn ordinary_name(name: &str) -> Result<(), Error> {
    if procedure_shaped(name) {
        Err(Error::InvalidAst(
            "a procedure name cannot be used as an ordinary value, binding, or declaration name",
        ))
    } else {
        Ok(())
    }
}

fn ordinary_path(path: &Path) -> Result<(), Error> {
    let parts = match path {
        Path::Absolute(parts) | Path::Relative(parts) => parts,
    };
    for part in parts {
        if let PathComponent::Name(name) = part {
            ordinary_name(name)?;
        }
    }
    Ok(())
}

fn ordinary_symbol(symbol: &Symbol) -> Result<(), Error> {
    let local_name = match symbol {
        Symbol::Local(name) => Some(name),
        Symbol::Unresolved(Path::Relative(parts)) => match parts.as_slice() {
            [PathComponent::Name(name)] => Some(name),
            _ => None,
        },
        _ => None,
    };
    if local_name.is_some_and(|name| name.starts_with(PROCEDURE_ARG_PREFIX)) {
        return Err(Error::InvalidAst("local name uses a reserved procedure argument prefix"));
    }
    match symbol {
        Symbol::Local(name) => ordinary_name(name),
        // Canonical references are also produced by parser desugarings such as
        // Unicode constructors. They must still obey the ordinary-name rule.
        Symbol::Unresolved(path) | Symbol::Unique(path) => ordinary_path(path),
        Symbol::Method(_) | Symbol::WithCandidates { .. } => Err(Error::InvalidAst(
            "submission cannot contain resolved method or overload candidates",
        )),
    }
}

#[cfg(test)]
mod tests;
