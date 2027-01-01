use indexmap::IndexMap;
use crate::error::*;
use crate::module::*;
use crate::syntax::ast::{Decl, Expr, ExprBody, Item, ItemBody, NameOccurrence, Pat, PatBody, PatRest, PatRestBody, Stmt};
use crate::runtime::*;

#[derive(Clone, Debug)]
pub struct CoreIR {
    pub globals: GlobalEnv,
    pub expressions: Vec<CoreExpr>,
}

pub(crate) const PROCEDURE_ARG_PREFIX: &str = "?proc_arg";

pub type GlobalEnv = IndexMap<Symbol, CoreExpr>;

pub type Label = String;        // label of record field or region

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CorePat {
    Wildcard,
    Lit(Lit),
    Var(Symbol),
    Con(Symbol, Vec<CorePat>),
    Tuple(Vec<CorePat>),
    Record(Vec<(Label, CorePat)>),
    Array(Vec<CorePat>, Option<CorePatRest>),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum CorePatRest {
    Any,
    Named(Symbol),
}

#[derive(Clone, Debug, PartialEq)]
pub enum CoreExpr {
    // functions
    Lam(CorePat, Box<CoreExpr>),    // lambda
    Builtin(Builtin),           // builtin functions

    // expressions
    GlobalVar(Symbol),                                // global variables
    Var(Symbol),                                      // local variables
    App(Box<CoreExpr>, Box<CoreExpr>),                // strict App `f x`
    Match(Box<CoreExpr>, Vec<(CorePat, CoreExpr)>),       // `match (e) { p1 => e1, ... }`
    IndexAccess(Box<CoreExpr>, Box<CoreExpr>),        // ex. `p[v]`
    TupleAccess(Box<CoreExpr>, usize),                // ex. `p.0`
    FieldAccess(Box<CoreExpr>, Label),                // ex. `p.x`

    Let(CorePat, Box<CoreExpr>, Box<CoreExpr>),       // [local] `let p = x in e`
    LetRec(Symbol, Box<CoreExpr>, Box<CoreExpr>), // [local] `let rec f = x in e`

    // values (saturated expressions)
    Lit(Lit),
    Con(Symbol, Vec<CoreExpr>),     // `Con "Cons" [x, xs]`, `Con "Nil" []`
    Tuple(Vec<CoreExpr>),           // `Tuple [e1, e2, ...]`
    Record(Vec<(Label, CoreExpr)>), // `Record [("x", e1), ("y", e2), ...]`

    Array(Vec<CoreExpr>),           // `Array [e1, e2, ...]`
    ArrayU8(Vec<CoreExpr>),         // `Array<u8> [e1, e2, ...]`
    ArrayU16(Vec<CoreExpr>),        // `Array<u16> [e1, e2, ...]`
    ArrayU32(Vec<CoreExpr>),        // `Array<u32> [e1, e2, ...]`
    ArrayU64(Vec<CoreExpr>),        // `Array<u64> [e1, e2, ...]`
    ArrayI64(Vec<CoreExpr>),        // `Array<i64> [e1, e2, ...]`
}

impl CoreExpr {
    pub fn local_var<S: Into<String>>(s: S) -> Self {
        CoreExpr::Var(Symbol::local(s))
    }

    // ---------------------------------------------------------
    pub fn lam(p: CorePat, e: CoreExpr) -> CoreExpr {
        CoreExpr::Lam(p, Box::new(e))
    }
    pub fn app(f: CoreExpr, x: CoreExpr) -> CoreExpr {
        CoreExpr::App(Box::new(f), Box::new(x))
    }
    pub fn if_(c: CoreExpr, t: CoreExpr, f: CoreExpr) -> CoreExpr {
        CoreExpr::match_(c, vec![
            (CorePat::Lit(Lit::Bool(true)), t),
            (CorePat::Wildcard, f),
        ])
    }
    pub fn match_(scrut: CoreExpr, arms: Vec<(CorePat, CoreExpr)>) -> CoreExpr {
        CoreExpr::Match(Box::new(scrut), arms)
    }
    pub fn index_access(t: CoreExpr, i: CoreExpr) -> CoreExpr {
        CoreExpr::IndexAccess(Box::new(t), Box::new(i))
    }
    pub fn tuple_access(t: CoreExpr, index: usize) -> CoreExpr {
        CoreExpr::TupleAccess(Box::new(t), index)
    }
    pub fn field_access(r: CoreExpr, label: Label) -> CoreExpr {
        CoreExpr::FieldAccess(Box::new(r), label)
    }

    pub fn let_(p: CorePat, x: CoreExpr, e: CoreExpr) -> CoreExpr {
        CoreExpr::Let(p, Box::new(x), Box::new(e))
    }
    pub fn letrec(f: Symbol, x: CoreExpr, e: CoreExpr) -> CoreExpr {
        CoreExpr::LetRec(f, Box::new(x), Box::new(e))
    }

    // ---------------------------------------------------------
    pub fn unit() -> CoreExpr {
        CoreExpr::Lit(Lit::Unit)
    }
    pub fn bool_(x: bool) -> CoreExpr {
        CoreExpr::Lit(Lit::Bool(x))
    }
    pub fn int(x: i64) -> CoreExpr {
        CoreExpr::Lit(Lit::Int(x))
    }
}

// -------------------------------------------------------------
impl CoreIR {
    /// Construct CoreIR with initial globals.
    pub fn new() -> CoreIR {
        CoreIR { globals: globals(), expressions: Vec::new() }
    }

    /// Lower resolved, specialized top-level AST items into Core IR.
    /// Procedure calls must carry a concrete procedure as their callee.
    /// The `?proc_arg` prefix is reserved for lowering-generated locals.
    pub fn lower(&mut self, items: &[Item]) -> Result<(), Error> {
        for item in items {
            self.lower_global_item(item)?;
        }
        Ok(())
    }
}

// -------------------------------------------------------------
impl CoreIR {
    fn lower_global_item(&mut self, item: &Item) -> Result<(), Error> {
        match &item.body {
            ItemBody::Decl(decl) => {
                match decl {
                    // Register constructor function for each variants.
                    Decl::NamedType(typedef) => {
                        for variant in &typedef.variants {
                            let e = make_con(variant.name(), variant.arity());
                            self.globals.insert(variant.name(), e);
                        }
                    }
                    _ => {}
                }
            }
            ItemBody::Stmt(stmt) => {
                match stmt {
                    // Register top-level functions or variables.
                    Stmt::Let(p, e) => {
                        let e = lower_expr(e)?;
                        if let PatBody::Var(NameOccurrence { value: sym @ Symbol::Unique(_), .. }) = &p.body {
                            self.globals.insert(sym.clone(), e);
                        } else {
                            // Match with local binders, then expose each binder as a
                            // global projection. The VM evaluates global code on
                            // access, so each projection repeats the match.
                            let mut local = lower_pat(p);
                            let mut bindings = Vec::new();
                            localize_global_pattern(&mut local, &mut bindings)?;
                            // Global bindings are evaluated on access. A pattern
                            // without binders has no access point, so check it
                            // with the other top-level expressions.
                            let check_without_bindings = bindings.is_empty();
                            for (global, local_symbol) in bindings {
                                let projection = CoreExpr::match_(e.clone(), vec![
                                    (local.clone(), CoreExpr::Var(local_symbol)),
                                ]);
                                self.globals.insert(global, projection);
                            }
                            if check_without_bindings {
                                self.expressions.push(CoreExpr::match_(e, vec![(local, CoreExpr::unit())]));
                            }
                        }
                    }
                    Stmt::LetRec(p, e) => {
                        let PatBody::Var(NameOccurrence { value: sym @ Symbol::Unique(_), .. }) = &p.body else {
                            return Err(Error::Message("unsupported recursive global pattern".into()));
                        };
                        self.globals.insert(sym.clone(), lower_expr(e)?);
                    }
                }
            }
            ItemBody::Expr(expr) => {
                let e = lower_expr(expr)?;
                self.expressions.push(e);
            }
        }
        Ok(())
    }
}

/// Convert a syntax pattern into the position-independent CoreIR pattern.
fn lower_pat(pat: &Pat) -> CorePat {
    match &pat.body {
        PatBody::Wildcard => CorePat::Wildcard,
        PatBody::Lit(lit) => CorePat::Lit(lit.clone()),
        PatBody::Var(name) => CorePat::Var(name.value.clone()),
        PatBody::Con(name, parts) => {
            CorePat::Con(name.value.clone(), parts.iter().map(lower_pat).collect())
        }
        PatBody::Tuple(parts) => CorePat::Tuple(parts.iter().map(lower_pat).collect()),
        PatBody::Record(fields) => CorePat::Record(
            fields.iter().map(|field| (field.name.clone(), lower_pat(&field.pat))).collect(),
        ),
        PatBody::Array(parts, rest) => {
            let rest = rest.as_ref().map(|PatRest { body, .. }| match body {
                PatRestBody::Any => CorePatRest::Any,
                PatRestBody::Named(name) => CorePatRest::Named(name.value.clone()),
            });
            CorePat::Array(parts.iter().map(lower_pat).collect(), rest)
        }
    }
}

/// Replace global binders by local binders for a match projection.
fn localize_global_pattern(
    pat: &mut CorePat,
    bindings: &mut Vec<(Symbol, Symbol)>,
) -> Result<(), Error> {
    fn localize(symbol: &mut Symbol, bindings: &mut Vec<(Symbol, Symbol)>) -> Result<(), Error> {
        if !matches!(symbol, Symbol::Unique(_)) {
            return Err(Error::Message("non-global binder in global pattern".into()));
        }
        let local = Symbol::local(format!("?global{}", bindings.len()));
        bindings.push((symbol.clone(), local.clone()));
        *symbol = local;
        Ok(())
    }
    match pat {
        CorePat::Var(symbol) => localize(symbol, bindings)?,
        CorePat::Con(_, parts) | CorePat::Tuple(parts) => {
            for part in parts { localize_global_pattern(part, bindings)?; }
        }
        CorePat::Record(fields) => {
            for (_, pattern) in fields { localize_global_pattern(pattern, bindings)?; }
        }
        CorePat::Array(parts, rest) => {
            for part in parts { localize_global_pattern(part, bindings)?; }
            if let Some(CorePatRest::Named(symbol)) = rest { localize(symbol, bindings)?; }
        }
        CorePat::Wildcard | CorePat::Lit(_) => {}
    }
    Ok(())
}

// -------------------------------------------------------------
/// Make constructor function as CoreExpr.
fn make_con(name: Symbol, arity: usize) -> CoreExpr {
    let mut args = Vec::with_capacity(arity);
    let mut vars = Vec::with_capacity(arity);
    for i in 0..arity {
        let v = format!("a{}", i);
        args.push(v.clone());
        vars.push(CoreExpr::local_var(v));
    }
    let mut e = CoreExpr::Con(name, vars);
    for v in args.into_iter().rev() {
        e = CoreExpr::lam(CorePat::Var(Symbol::local(v)), e)
    }
    e
}

// -------------------------------------------------------------
/// Construct global or local symbol.
fn symbol<S: Into<String>>(s: S) -> Symbol {
    let s = s.into();
    if s.starts_with("::") {
        let xs: Vec<_> = s.split("::").collect();
        Symbol::Unique(Path::absolute(xs[1..].to_vec()))
    }
    else {
        Symbol::local(s)
    }
}

// -------------------------------------------------------------
/// Construct initial GlobalEnv.
fn globals() -> GlobalEnv {
    let mut global = GlobalEnv::new();
    for b in ALL_BUILTINS {
        let sym = symbol(format!("::core::{}", b.name()));
        global.insert(sym, CoreExpr::Builtin(b.clone()));
    }
    global
}

// -------------------------------------------------------------
fn lower_local_items(items: &[Item]) -> Result<CoreExpr, Error> {
    match items {
        [] => Ok(CoreExpr::unit()),
        [head, tail@..] => match &head.body {
            ItemBody::Decl(_) => unreachable!(),
            ItemBody::Stmt(stmt) => match stmt {
                Stmt::Let(p, x) => {
                    let x = lower_expr(x)?;
                    let e = lower_local_items(tail)?;
                    Ok(CoreExpr::let_(lower_pat(p), x, e))
                }
                Stmt::LetRec(p, x) => {
                    let PatBody::Var(NameOccurrence { value: sym @ Symbol::Local(_), .. }) = &p.body else { unreachable!("non-local var pattern: {:?}", p) };
                    let x = lower_expr(x)?;
                    let e = lower_local_items(tail)?;
                    Ok(CoreExpr::letrec(sym.clone(), x, e))
                }
            },
            ItemBody::Expr(expr) => match tail {
                [] => lower_expr(expr),
                _ => {
                    let x = lower_expr(expr)?;
                    let e = lower_local_items(tail)?;
                    Ok(CoreExpr::let_(CorePat::Wildcard, x, e))
                }
            },
        },
    }
}

fn lower_procedure_call(callee: &Expr, args: &[Expr]) -> Result<CoreExpr, Error> {
    let ExprBody::Proc(params, body) = &callee.body else {
        return Err(Error::InvalidAst("lowering a procedure call requires a specialized callee"));
    };
    let mut call = lower_expr(body)?;
    if args.is_empty() {
        return Ok(CoreExpr::app(CoreExpr::lam(CorePat::Wildcard, call), CoreExpr::unit()));
    }

    for param in params.iter().rev() {
        call = CoreExpr::lam(lower_pat(param), call);
    }

    let mut bindings = Vec::with_capacity(args.len());
    for (index, arg) in args.iter().enumerate() {
        let name = Symbol::local(format!("{PROCEDURE_ARG_PREFIX}{index}"));
        bindings.push((CorePat::Var(name.clone()), lower_expr(arg)?));
        call = CoreExpr::app(call, CoreExpr::Var(name));
    }
    for (pat, arg) in bindings.into_iter().rev() {
        call = CoreExpr::let_(pat, arg, call);
    }
    // The application lowers its function in a separate lexical environment.
    // Keep the synthesized bindings inside that environment.
    Ok(CoreExpr::app(CoreExpr::lam(CorePat::Wildcard, call), CoreExpr::unit()))
}

fn lower_expr(expr: &Expr) -> Result<CoreExpr, Error> {
    match &expr.body {
        ExprBody::Proc(..) => Err(Error::InvalidAst("a procedure cannot be lowered as a value")),
        ExprBody::ProcCall(callee, args) => lower_procedure_call(callee, args),
        ExprBody::Var(sym) => {
            let sym = &sym.value;
            match sym {
                Symbol::Local(_) => Ok(CoreExpr::Var(sym.clone())),
                Symbol::Unique(_) => Ok(CoreExpr::GlobalVar(sym.clone())),
                Symbol::Unresolved(_) | Symbol::Method(_) | Symbol::WithCandidates { .. } => {
                    Err(Error::UnboundVariable(sym.clone()))
                }
            }
        }
        ExprBody::Abs(p, e) => {
            let e = lower_expr(e)?;
            Ok(CoreExpr::lam(lower_pat(p), e))
        }
        ExprBody::App(f, x) => {
            let f = lower_expr(f)?;
            let x = lower_expr(x)?;
            Ok(CoreExpr::app(f, x))
        }
        ExprBody::Block(items) => {
            lower_local_items(items)
        }
        ExprBody::Builtin(b) => {
            Ok(CoreExpr::Builtin(b.clone()))
        }
        ExprBody::If(c, t, f) => {
            let c = lower_expr(c)?;
            let t = lower_expr(t)?;
            let f = lower_expr(f)?;
            Ok(CoreExpr::if_(c, t, f))
        }
        ExprBody::Match(scrut, arms) => {
            let scrut = lower_expr(scrut)?;
            let mut xs = Vec::new();
            for arm in arms {
                let e = lower_expr(&arm.expr)?;
                xs.push((lower_pat(&arm.pat), e))
            }
            Ok(CoreExpr::match_(scrut, xs))
        }
        ExprBody::IndexAccess(e, i) => {
            let e = lower_expr(e)?;
            let i = lower_expr(i)?;
            Ok(CoreExpr::index_access(e, i))
        }
        ExprBody::TupleAccess(e, index) => {
            let e = lower_expr(e)?;
            Ok(CoreExpr::tuple_access(e, index.index))
        }
        ExprBody::FieldAccess(e, label) => {
            let e = lower_expr(e)?;
            Ok(CoreExpr::field_access(e, label.name.clone()))
        }

        ExprBody::Lit(x) => {
            Ok(CoreExpr::Lit(x.clone()))
        }
        ExprBody::Con(sym, es) => {
            let mut xs = Vec::new();
            for e in es.iter() {
                let e = lower_expr(e)?;
                xs.push(e);
            }
            Ok(CoreExpr::Con(sym.value.clone(), xs))
        }
        ExprBody::Array(es) => {
            let mut xs = Vec::new();
            for e in es.iter() {
                let e = lower_expr(e)?;
                xs.push(e);
            }

            use crate::typesys::*;
            let elem_ty = match &expr.ty {
                Some(Type::Array(ty)) => ty,
                Some(Type::App(_, ty_expr)) => ty_expr.as_ref_type(),
                _ => return Err(Error::InvalidAst("lowering an array requires its inferred array type")),
            };
            let a = {
                if elem_ty.is_int() {
                    CoreExpr::ArrayI64(xs)
                }
                else if elem_ty.is_u8() {
                    CoreExpr::ArrayU8(xs)
                }
                else if elem_ty.is_u16() {
                    CoreExpr::ArrayU16(xs)
                }
                else if elem_ty.is_u32() {
                    CoreExpr::ArrayU32(xs)
                }
                else if elem_ty.is_u64() {
                    CoreExpr::ArrayU64(xs)
                }
                else {
                    CoreExpr::Array(xs)
                }
            };
            Ok(a)
        }
        ExprBody::Tuple(es) => {
            let mut xs = Vec::new();
            for e in es.iter() {
                let e = lower_expr(e)?;
                xs.push(e);
            }
            Ok(CoreExpr::Tuple(xs))
        }
        ExprBody::Record(fields) => {
            let mut xs = Vec::new();
            for field in fields {
                let e = lower_expr(&field.value)?;
                xs.push((field.name.clone(), e));
            }
            Ok(CoreExpr::Record(xs))
        }

        ExprBody::RawTraitRecord(_) => unreachable!(),
        ExprBody::TraitRecord(_) => unreachable!(),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn lower_pat_converts_all_forms_and_preserves_literal_identity() {
        let items = crate::api::parse_test::parse(
            r"\(_, 1, Node x, @{field = y}, @[z], @[a, ..], @[b, tail..]). ()",
        ).unwrap();
        let ItemBody::Expr(expr) = &items[0].body else { panic!("expected expression") };
        let ExprBody::Abs(pat, _) = &expr.body else { panic!("expected lambda") };
        assert!(pat.span.is_some());
        let literal: crate::syntax::ast::Lit = Lit::Int(1);
        let literal: crate::vm::Lit = literal;
        let var = |name| CorePat::Var(Symbol::unresolved(name));
        assert_eq!(lower_pat(pat), CorePat::Tuple(vec![
            CorePat::Wildcard,
            CorePat::Lit(literal),
            CorePat::Con(Symbol::unresolved("Node"), vec![var("x")]),
            CorePat::Record(vec![("field".into(), var("y"))]),
            CorePat::Array(vec![var("z")], None),
            CorePat::Array(vec![var("a")], Some(CorePatRest::Any)),
            CorePat::Array(vec![var("b")], Some(CorePatRest::Named(Symbol::unresolved("tail")))),
        ]));
    }
}
