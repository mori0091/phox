use crate::source::SourceSpan;
use std::fmt;
use std::collections::HashSet;
use super::{Lit, NameOccurrence};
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

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct Pat {
    pub span: Option<SourceSpan>,
    pub body: PatBody,
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct PatField {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub name: String,
    pub pat: Pat,
}

impl PatField {
    pub fn new(name: String, pat: Pat) -> Self {
        Self { span: None, name_span: None, name, pat }
    }
}

impl fmt::Debug for PatField {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&(&self.name, &self.pat), f)
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum PatBody {
    Wildcard,                   // `_`
    Lit(Lit),                   // `()`, `true`, `1`, etc.
    Var(NameOccurrence<Symbol>),                // `x`
    Con(NameOccurrence<Symbol>, Vec<Pat>),      // `Cons x xs`
    Tuple(Vec<Pat>),            // `(p,)`, `(p1, p2)`
    Record(Vec<PatField>),
    Array(Vec<Pat>, Option<PatRest>), // `@[]`, `@[p, ps..]`
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct PatRest {
    pub span: Option<SourceSpan>,
    pub body: PatRestBody,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum PatRestBody {
    Named(NameOccurrence<Symbol>),              // `ps..`
    Any,                        // `..`
}

impl Pat {
    pub fn pat(body: PatBody) -> Self {
        Self { span: None, body }
    }

    pub(crate) fn with_span(mut self, span: SourceSpan) -> Self {
        self.span = Some(span);
        self
    }

    /// Visit variable bindings in source order, including named array rests.
    pub(crate) fn visit_bindings(&self, visit: &mut impl FnMut(&Symbol)) {
        match &self.body {
            PatBody::Var(symbol) => visit(&symbol.value),
            PatBody::Con(_, parts) | PatBody::Tuple(parts) => {
                for part in parts { part.visit_bindings(visit); }
            }
            PatBody::Record(fields) => {
                for field in fields { field.pat.visit_bindings(visit); }
            }
            PatBody::Array(parts, rest) => {
                for part in parts { part.visit_bindings(visit); }
                if let Some(PatRest { body: PatRestBody::Named(symbol), .. }) = rest { visit(&symbol.value); }
            }
            PatBody::Wildcard | PatBody::Lit(_) => {}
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
        Self::pat(PatBody::Var(NameOccurrence::new(Symbol::local(s))))
    }
    pub fn unresolved_var<S: Into<String>>(s: S) -> Self {
        Self::pat(PatBody::Var(NameOccurrence::new(Symbol::unresolved(s))))
    }
    pub fn unresolved_con<S: Into<String>>(s: S, args: Vec<Pat>) -> Self {
        Self::pat(PatBody::Con(NameOccurrence::new(Symbol::unresolved(s)), args))
    }
    pub fn unresolved_qcon(path: Path, args: Vec<Pat>) -> Self {
        Self::pat(PatBody::Con(NameOccurrence::new(Symbol::Unresolved(path)), args))
    }
    pub fn con(name: Symbol, es: Vec<Pat>) -> Self {
        Self::pat(PatBody::Con(NameOccurrence::new(name), es))
    }
    pub fn u32_(x: u32) -> Self {
        Self::pat(PatBody::Lit(Lit::U32(x)))
    }
    pub fn unicode_scalar_value(cp: u32) -> Self {
        Pat::con(Symbol::unicode_mk_scalar_value(), vec![
            Pat::u32_(cp)
        ])
    }
}

impl PatRest {
    pub fn rest(body: PatRestBody) -> Self {
        Self { span: None, body }
    }

    pub(crate) fn with_span(mut self, span: SourceSpan) -> Self {
        self.span = Some(span);
        self
    }
}

// Declaration display can expose patterns through derived Debug on its bodies.
impl fmt::Debug for Pat {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.body, f)
    }
}

impl fmt::Debug for PatRest {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.body, f)
    }
}

impl fmt::Display for Pat {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.body {
            PatBody::Lit(a) => write!(f, "{}", a),
            PatBody::Var(x) => write!(f, "{}", x.value),
            PatBody::Wildcard => write!(f, "_"),
            PatBody::Con(name, args) => {
                if args.is_empty() {
                    write!(f, "{}", name.value)
                }
                else {
                    let s: Vec<String> = args.iter().map(|arg| arg.to_string()).collect();
                    write!(f, "{} {}", name.value, s.join(" "))
                }
            }
            PatBody::Tuple(es) => {
                assert!(!es.is_empty());
                if es.len() == 1 {
                    write!(f, "({},)", es[0])
                }
                else {
                    let s: Vec<String> = es.iter().map(|t| t.to_string()).collect();
                    write!(f, "({})", s.join(", "))
                }
            }
            PatBody::Record(fields) => {
                if fields.is_empty() {
                    write!(f, "@{{}}")
                }
                else {
                    let s: Vec<String>
                        = fields.iter()
                                .map(|field| format!("{} = {}", field.name, field.pat))
                                .collect();
                    write!(f, "@{{ {} }}", s.join(", "))
                }
            }
            PatBody::Array(ps, rest) => {
                let mut xs: Vec<_>
                    = ps.iter()
                        .map(|p| format!("{}", p))
                        .collect();
                if let Some(rest) = rest {
                    match &rest.body {
                        PatRestBody::Named(s) => xs.push(format!("{}..", s.value)),
                        PatRestBody::Any => xs.push("..".to_string()),
                    }
                }
                write!(f, "@[{}]", xs.join(", "))
            }
        }
    }
}
