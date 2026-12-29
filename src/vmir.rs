use crate::error::*;
use crate::module::*;
use crate::syntax::ast;
use crate::coreir::*;
use crate::vm;

pub struct VMIR {
    pub globals: vm::GlobalEnv,
    pub code: vm::Code,
}

impl VMIR {
    pub fn new() -> VMIR {
        VMIR {
            globals: vm::GlobalEnv::new(),
            code: vm::Code::unit(),
        }
    }

    pub fn lower(&mut self, c: &CoreIR) -> Result<(), Error> {
        for (sym, e) in &c.globals {
            let t = lower_expr(&mut vec![], e)?;
            self.globals.insert(sym.clone(), t);
        }
        let mut es = Vec::new();
        for e in &c.expressions {
            let e = lower_expr(&mut vec![], e)?;
            es.push(e);
        }
        self.code = vm::Code::block(es);
        Ok(())
    }
}

fn de_bruijn_index_push(env: &mut Vec<Symbol>, v: &Symbol) {
    env.push(v.clone());
}

fn de_bruijn_index_lookup(env: &Vec<Symbol>, v: &Symbol) -> Result<usize, Error> {
    env.iter()
       .rev()
       .position(|s| v == s)
       .ok_or_else(|| Error::UnboundVariable(v.clone()))
}

fn lower_pat(env: &mut Vec<Symbol>, p: &ast::Pat) -> vm::Pat {
    match &p.body {
        ast::PatBody::Wildcard => {
            vm::Pat::Wildcard
        }
        ast::PatBody::Var(v) => {
            de_bruijn_index_push(env, &v.value);
            vm::Pat::Var
        }
        ast::PatBody::Lit(x) => {
            vm::Pat::Lit(x.clone())
        }
        ast::PatBody::Con(name, xs) => {
            let xs: Vec<_> = xs.iter().map(|p| lower_pat(env, p)).collect();
            vm::Pat::Con(name.value.clone(), xs)
        }
        ast::PatBody::Tuple(xs) => {
            let xs: Vec<_> = xs.iter().map(|p| lower_pat(env, p)).collect();
            vm::Pat::Tuple(xs)
        }
        ast::PatBody::Record(fs) => {
            let fs: Vec<_> = fs.iter().map(|field| (field.name.clone(), lower_pat(env, &field.pat))).collect();
            vm::Pat::Record(fs)
        }
        ast::PatBody::Array(xs, rest) => {
            let xs: Vec<_> = xs.iter().map(|p| lower_pat(env, p)).collect();
            let rest = match rest.as_ref().map(|rest| &rest.body) {
                None => None,
                Some(ast::PatRestBody::Any) => Some(vm::PatRest::Any),
                Some(ast::PatRestBody::Named(v)) => {
                    de_bruijn_index_push(env, &v.value);
                    Some(vm::PatRest::Named)
                }
            };
            vm::Pat::Array(xs, rest)
        }
    }
}

fn lower_expr(env: &mut Vec<Symbol>, expr: &CoreExpr) -> Result<vm::Code, Error> {
    // Only the current expression can see the bindings it adds.
    let scope_start = env.len();
    let result = lower_expr_inner(env, expr);
    env.truncate(scope_start);
    result
}

fn lower_expr_inner(env: &mut Vec<Symbol>, expr: &CoreExpr) -> Result<vm::Code, Error> {
    match expr {
        CoreExpr::Let(p, x, e) => {
            let x = lower_expr(env, x)?;
            let p = lower_pat(env, p);
            let e = lower_expr(env, e)?;
            Ok(vm::Code::let_p0(p, x, e))
        }
        CoreExpr::LetRec(s, x, e) => {
            de_bruijn_index_push(env, s);
            let x = lower_expr(env, x)?;
            let e = lower_expr(env, e)?;
            Ok(vm::Code::letrec(x, e))
        }

        CoreExpr::GlobalVar(sym) => {
            Ok(vm::Code::GlobalVar(sym.clone()))
        }
        CoreExpr::Var(sym) => {
            let index = de_bruijn_index_lookup(env, sym)?;
            Ok(vm::Code::Var(index))
        }

        CoreExpr::Lam(pat, expr) => {
            match &pat.body {
                ast::PatBody::Var(v) => {
                    de_bruijn_index_push(env, &v.value);
                    let e = lower_expr(env, expr)?;
                    Ok(vm::Code::lam(e))
                }
                _ => {
                    de_bruijn_index_push(env, &Symbol::local("?"));
                    let p = lower_pat(env, pat);
                    let e = lower_expr(env, expr)?;
                    Ok(vm::Code::lam_p1(p, e))
                }
            }
        }
        CoreExpr::App(f, x) => {
            let f = lower_expr(env, f)?;
            let x = lower_expr(env, x)?;
            Ok(vm::Code::app(f, x))
        }
        CoreExpr::Builtin(b) => {
            let mut e = vm::Code::Builtin(b.clone());
            for _ in 0..b.arity() {
                e = vm::Code::lam(e);
            }
            Ok(e)
        }
        CoreExpr::Match(scrut, arms) => {
            let scrut = lower_expr(env, scrut)?;
            let scope_start = env.len();
            let mut xs = Vec::with_capacity(arms.len());
            for (p, e) in arms {
                let p = lower_pat(env, p);
                let body = lower_expr(env, e);
                env.truncate(scope_start);
                xs.push((p, body?));
            }
            Ok(vm::Code::match_(scrut, xs))
        }

        CoreExpr::IndexAccess(a, i) => {
            let a = lower_expr(env, a)?;
            let i = lower_expr(env, i)?;
            Ok(vm::Code::index_access(a, i))
        }
        CoreExpr::TupleAccess(t, index) => {
            let t = lower_expr(env, t)?;
            Ok(vm::Code::tuple_access(t, *index))
        }
        CoreExpr::FieldAccess(r, label) => {
            let r = lower_expr(env, r)?;
            Ok(vm::Code::field_access(r, label.clone()))
        }

        CoreExpr::Lit(x) => {
            Ok(vm::Code::Lit(x.clone()))
        }
        CoreExpr::Con(name, xs) => {
            let args = lower_expr_vec(env, xs)?;
            let t = vm::Code::Con(name.clone(), args.len());
            Ok(vm::Code::clo(t, args))
        }
        CoreExpr::Array(xs) => {
            let args = lower_expr_vec(env, xs)?;
            let t = vm::Code::Array(args.len());
            Ok(vm::Code::clo(t, args))
        }
        CoreExpr::ArrayU8(xs) => {
            let args = lower_expr_vec(env, xs)?;
            let t = vm::Code::ArrayU8(args.len());
            Ok(vm::Code::clo(t, args))
        }
        CoreExpr::ArrayU16(xs) => {
            let args = lower_expr_vec(env, xs)?;
            let t = vm::Code::ArrayU16(args.len());
            Ok(vm::Code::clo(t, args))
        }
        CoreExpr::ArrayU32(xs) => {
            let args = lower_expr_vec(env, xs)?;
            let t = vm::Code::ArrayU32(args.len());
            Ok(vm::Code::clo(t, args))
        }
        CoreExpr::ArrayU64(xs) => {
            let args = lower_expr_vec(env, xs)?;
            let t = vm::Code::ArrayU64(args.len());
            Ok(vm::Code::clo(t, args))
        }
        CoreExpr::ArrayI64(xs) => {
            let args = lower_expr_vec(env, xs)?;
            let t = vm::Code::ArrayI64(args.len());
            Ok(vm::Code::clo(t, args))
        }
        CoreExpr::Tuple(xs) => {
            let args = lower_expr_vec(env, xs)?;
            let t = vm::Code::Tuple(args.len());
            Ok(vm::Code::clo(t, args))
        }
        CoreExpr::Record(fs) => {
            let mut ix = Vec::with_capacity(fs.len());
            let mut args = Vec::with_capacity(fs.len());
            for (f, x) in fs {
                let e = lower_expr(env, x)?;
                args.push(e);
                ix.push(f.clone())
            }
            let t = vm::Code::Record(ix);
            Ok(vm::Code::clo(t, args))
        }
    }
}

fn lower_expr_vec(env: &mut Vec<Symbol>, xs: &Vec<CoreExpr>) -> Result<Vec<vm::Code>, Error> {
    let mut args = Vec::with_capacity(xs.len());
    for x in xs {
        let e = lower_expr(env, x)?;
        args.push(e);
    }
    Ok(args)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn lower_expr_restores_environment_on_success_and_error() {
        let incoming = vec![Symbol::local("outer"), Symbol::local("nearest")];
        let mut env = incoming.clone();
        let expr = CoreExpr::let_(
            ast::Pat::local_var("inner"),
            CoreExpr::int(1),
            CoreExpr::local_var("outer"),
        );
        let code = lower_expr(&mut env, &expr).unwrap();
        assert_eq!(code, vm::Code::let_p0(vm::Pat::Var, vm::Code::int(1), vm::Code::Var(2)));
        assert_eq!(env, incoming);

        let missing = Symbol::local("missing");
        let expr = CoreExpr::let_(
            ast::Pat::local_var("inner"),
            CoreExpr::int(1),
            CoreExpr::Var(missing.clone()),
        );
        assert!(matches!(
            lower_expr(&mut env, &expr),
            Err(Error::UnboundVariable(symbol)) if symbol == missing
        ));
        assert_eq!(env, incoming);
    }
}
