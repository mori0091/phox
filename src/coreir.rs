use indexmap::IndexMap;
use crate::error::*;
use crate::module::*;
use crate::syntax::ast::*;
use crate::runtime::*;

#[derive(Clone, Debug)]
pub struct CoreIR {
    pub globals: GlobalEnv,
    pub expressions: Vec<CoreExpr>,
}

pub(crate) const PROCEDURE_ARG_PREFIX: &str = "?proc_arg";

pub type GlobalEnv = IndexMap<Symbol, CoreExpr>;

pub type Label = String;        // label of record field or region

#[derive(Clone, Debug, PartialEq)]
pub enum CoreExpr {
    // functions
    Lam(Pat, Box<CoreExpr>),    // lambda
    Builtin(Builtin),           // builtin functions

    // expressions
    GlobalVar(Symbol),                                // global variables
    Var(Symbol),                                      // local variables
    App(Box<CoreExpr>, Box<CoreExpr>),                // strict App `f x`
    Match(Box<CoreExpr>, Vec<(Pat, CoreExpr)>),       // `match (e) { p1 => e1, ... }`
    IndexAccess(Box<CoreExpr>, Box<CoreExpr>),        // ex. `p[v]`
    TupleAccess(Box<CoreExpr>, usize),                // ex. `p.0`
    FieldAccess(Box<CoreExpr>, Label),                // ex. `p.x`

    Let(Pat, Box<CoreExpr>, Box<CoreExpr>),       // [local] `let p = x in e`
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
    pub fn lam(p: Pat, e: CoreExpr) -> CoreExpr {
        CoreExpr::Lam(p, Box::new(e))
    }
    pub fn app(f: CoreExpr, x: CoreExpr) -> CoreExpr {
        CoreExpr::App(Box::new(f), Box::new(x))
    }
    pub fn if_(c: CoreExpr, t: CoreExpr, f: CoreExpr) -> CoreExpr {
        CoreExpr::match_(c, vec![
            (Pat::pat(PatBody::Lit(Lit::Bool(true))), t),
            (Pat::pat(PatBody::Wildcard), f),
        ])
    }
    pub fn match_(scrut: CoreExpr, arms: Vec<(Pat, CoreExpr)>) -> CoreExpr {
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

    pub fn let_(p: Pat, x: CoreExpr, e: CoreExpr) -> CoreExpr {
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
                            let mut local = p.clone();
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

/// Replace global binders by local binders for a match projection.
fn localize_global_pattern(
    pat: &mut Pat,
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
    match &mut pat.body {
        PatBody::Var(symbol) => localize(&mut symbol.value, bindings)?,
        PatBody::Con(_, parts) | PatBody::Tuple(parts) => {
            for part in parts { localize_global_pattern(part, bindings)?; }
        }
        PatBody::Record(fields) => {
            for field in fields { localize_global_pattern(&mut field.pat, bindings)?; }
        }
        PatBody::Array(parts, rest) => {
            for part in parts { localize_global_pattern(part, bindings)?; }
            if let Some(PatRest { body: PatRestBody::Named(symbol), .. }) = rest { localize(&mut symbol.value, bindings)?; }
        }
        PatBody::Wildcard | PatBody::Lit(_) => {}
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
        e = CoreExpr::lam(Pat::local_var(v), e)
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
                    Ok(CoreExpr::let_(p.clone(), x, e))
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
                    Ok(CoreExpr::let_(Pat::pat(PatBody::Wildcard), x, e))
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
        return Ok(CoreExpr::app(CoreExpr::lam(Pat::pat(PatBody::Wildcard), call), CoreExpr::unit()));
    }

    for param in params.iter().rev() {
        call = CoreExpr::lam(param.clone(), call);
    }

    let mut bindings = Vec::with_capacity(args.len());
    for (index, arg) in args.iter().enumerate() {
        let name = Symbol::local(format!("{PROCEDURE_ARG_PREFIX}{index}"));
        bindings.push((Pat::pat(PatBody::Var(NameOccurrence::new(name.clone()))), lower_expr(arg)?));
        call = CoreExpr::app(call, CoreExpr::Var(name));
    }
    for (pat, arg) in bindings.into_iter().rev() {
        call = CoreExpr::let_(pat, arg, call);
    }
    // The application lowers its function in a separate lexical environment.
    // Keep the synthesized bindings inside that environment.
    Ok(CoreExpr::app(CoreExpr::lam(Pat::pat(PatBody::Wildcard), call), CoreExpr::unit()))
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
            Ok(CoreExpr::lam(p.clone(), e))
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
                xs.push((arm.pat.clone(), e))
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
