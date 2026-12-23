use std::fmt;
use std::collections::HashSet;
use super::Lit;
use crate::module::*;

pub(crate) fn binding_name(symbol: &Symbol) -> Option<&str> {
    match symbol {
        Symbol::Local(name) => Some(name),
        Symbol::Unresolved(Path::Relative(parts)) => match parts.as_slice() {
            [PathComponent::Name(name)] => Some(name),
            _ => None,
        },
        Symbol::Unique(path) => match path.last() {
            Some(PathComponent::Name(name)) => Some(name),
            _ => None,
        },
        _ => None,
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum Pat {
    Wildcard,                   // `_`
    Lit(Lit),                   // `()`, `true`, `1`, etc.
    Var(Symbol),                // `x`
    Con(Symbol, Vec<Pat>),      // `Cons x xs`
    Tuple(Vec<Pat>),            // `(p,)`, `(p1, p2)`
    Record(Vec<(String, Pat)>),
    Array(Vec<Pat>, Option<PatRest>), // `@[]`, `@[p, ps..]`
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum PatRest {
    Named(Symbol),              // `ps..`
    Any,                        // `..`
}

impl Pat {
    /// Visit variable bindings in source order, including named array rests.
    pub(crate) fn visit_bindings(&self, visit: &mut impl FnMut(&Symbol)) {
        match self {
            Pat::Var(symbol) => visit(symbol),
            Pat::Con(_, parts) | Pat::Tuple(parts) => {
                for part in parts { part.visit_bindings(visit); }
            }
            Pat::Record(fields) => {
                for (_, part) in fields { part.visit_bindings(visit); }
            }
            Pat::Array(parts, rest) => {
                for part in parts { part.visit_bindings(visit); }
                if let Some(PatRest::Named(symbol)) = rest { visit(symbol); }
            }
            Pat::Wildcard | Pat::Lit(_) => {}
        }
    }

    /// Return the first repeated binding in this pattern, including nested parts.
    pub(crate) fn repeated_binding(&self) -> Option<String> {
        let mut seen = HashSet::new();
        let mut repeated = None;
        self.visit_bindings(&mut |symbol| {
            if let Some(name) = binding_name(symbol) {
                if !seen.insert(name.to_owned()) && repeated.is_none() {
                    repeated = Some(name.to_owned());
                }
            }
        });
        repeated
    }

    pub fn local_var<S: Into<String>>(s: S) -> Self {
        Pat::Var(Symbol::local(s))
    }
    pub fn unresolved_var<S: Into<String>>(s: S) -> Self {
        Pat::Var(Symbol::unresolved(s))
    }
    pub fn unresolved_con<S: Into<String>>(s: S, args: Vec<Pat>) -> Self {
        Pat::Con(Symbol::unresolved(s), args)
    }
    pub fn unresolved_qcon(path: Path, args: Vec<Pat>) -> Self {
        Pat::Con(Symbol::Unresolved(path), args)
    }
    pub fn con(name: Symbol, es: Vec<Pat>) -> Self {
        Pat::Con(name, es)
    }
    pub fn u32_(x: u32) -> Self {
        Pat::Lit(Lit::U32(x))
    }
    pub fn unicode_scalar_value(cp: u32) -> Self {
        Pat::con(Symbol::unicode_mk_scalar_value(), vec![
            Pat::u32_(cp)
        ])
    }
}

impl fmt::Display for Pat {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Pat::Lit(a) => write!(f, "{}", a),
            Pat::Var(x) => write!(f, "{}", x),
            Pat::Wildcard => write!(f, "_"),
            Pat::Con(name, args) => {
                if args.is_empty() {
                    write!(f, "{}", name)
                }
                else {
                    let s: Vec<String> = args.iter().map(|arg| arg.to_string()).collect();
                    write!(f, "{} {}", name, s.join(" "))
                }
            }
            Pat::Tuple(es) => {
                assert!(!es.is_empty());
                if es.len() == 1 {
                    write!(f, "({},)", es[0])
                }
                else {
                    let s: Vec<String> = es.iter().map(|t| t.to_string()).collect();
                    write!(f, "({})", s.join(", "))
                }
            }
            Pat::Record(fields) => {
                if fields.is_empty() {
                    write!(f, "@{{}}")
                }
                else {
                    let s: Vec<String>
                        = fields.iter()
                                .map(|(k, v)| format!("{} = {}", k, v))
                                .collect();
                    write!(f, "@{{ {} }}", s.join(", "))
                }
            }
            Pat::Array(ps, rest) => {
                let mut xs: Vec<_>
                    = ps.iter()
                        .map(|p| format!("{}", p))
                        .collect();
                if let Some(rest) = rest {
                    match rest {
                        PatRest::Named(s) => xs.push(format!("{}..", s)),
                        PatRest::Any => xs.push("..".to_string()),
                    }
                }
                write!(f, "@[{}]", xs.join(", "))
            }
        }
    }
}
