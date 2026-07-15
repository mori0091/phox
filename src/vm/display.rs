use super::*;
use crate::module::*;
use std::fmt;

impl fmt::Display for RuntimeError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            // ---- Runtime errors that may be caused by a programming error.
            RuntimeError::DivisionByZero =>
                write!(f, "division by zero"),
            RuntimeError::NonExhaustiveMatch(clo) =>
                write!(f, "non-exhaustive match: no pattern matched value `{}`", clo),
            RuntimeError::IndexOutOfBounds =>
                write!(f, "index out of bounds"),

            // ---- Runtime errors that shouldn't normally occur.
            RuntimeError::Fatal =>
                write!(f, "fatal error"),
            RuntimeError::GlobalVariableNotFound(sym) =>
                write!(f, "global variable not found: `{}`", sym),
            RuntimeError::VariableNotFound(index) =>
                write!(f, "local variable not found: `?{}`", index),
        }
    }
}

impl fmt::Display for Pat {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Pat::Var => write!(f, "?"),
            Pat::Wildcard => write!(f, "_"),
            Pat::Lit(x) => write!(f, "{}", x),
            Pat::Con(c, xs) => {
                let mut ys = Vec::with_capacity(1 + xs.len());
                ys.push(c.pretty());
                for x in xs {
                    match x {
                        Pat::Con(_, zs) if zs.len() > 0 => ys.push(format!("({})", x)),
                        _ => ys.push(format!("{}", x)),
                    }
                }
                write!(f, "{}", ys.join(" "))
            }
            Pat::Tuple(xs) => {
                match xs.len() {
                    0 => unreachable!(),
                    1 => write!(f, "({},)", xs[0]),
                    _ => {
                        let ys: Vec<_> = xs.iter().map(|x| x.to_string()).collect();
                        write!(f, "({})", ys.join(", "))
                    }
                }
            }
            Pat::Record(fs) => {
                let mut ys = Vec::with_capacity(fs.len());
                for (label, pat) in fs {
                    let label = PathComponent::Name(label.clone()).pretty();
                    ys.push(format!("{} = {}", label, pat));
                }
                write!(f, "@{{{}}}", ys.join(", "))
            }
            Pat::Array(ps, rest) => {
                let mut xs: Vec<_>
                    = ps.iter()
                        .map(|p| format!("{}", p))
                        .collect();
                if let Some(rest) = rest {
                    match rest {
                        PatRest::Named => xs.push("?..".to_string()),
                        PatRest::Any => xs.push("..".to_string()),
                    }
                }
                write!(f, "@[{}]", xs.join(", "))
            }
        }
    }
}

fn escape_char(cp: u32) -> String {
    match char::from_u32(cp) {
        Some(c) => match c {
            '\\' => "\\\\".to_string(),
            '\'' => "\\'".to_string(),
            '\n' => "\\n".to_string(),
            '\r' => "\\r".to_string(),
            '\t' => "\\t".to_string(),
            '\0' => "\\0".to_string(),
            c if c.is_control() => format!("\\u{{{:X}}}", cp),
            c => c.to_string(),
        },
        None => format!("\\u{{{:X}}}", cp),
    }
}

fn decode_utf8(bytes: &[u8]) -> String {
    match std::str::from_utf8(bytes) {
        Ok(s) => s.to_string(),
        Err(_) => unreachable!(),
    }
}

fn escape_string(s: &str) -> String {
    let mut out = String::new();
    for c in s.chars() {
        match c {
            '\\' => out.push_str("\\\\"),
            '"'  => out.push_str("\\\""),
            '\n' => out.push_str("\\n"),
            '\r' => out.push_str("\\r"),
            '\t' => out.push_str("\\t"),
            '\0' => out.push_str("\\0"),
            c if c.is_control() => {
                out.push_str(&format!("\\u{{{:X}}}", c as u32));
            }
            c => out.push(c),
        }
    }
    out
}

impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Unit    => write!(f, "()"),
            Value::Bool(b) => write!(f, "{b}"),
            Value::I64(i)  => write!(f, "{i}"),
            Value::U8(u)   => write!(f, "{u}"),
            Value::U16(u)  => write!(f, "{u}"),
            Value::U32(u)  => write!(f, "{u}"),
            Value::U64(u)  => write!(f, "{u}"),

            // Unicode Scalar Value
            Value::Con(c, args) if c == &Symbol::unicode_mk_scalar_value() && args.len() == 1 => {
                let Term::Val(Value::U32(cp)) = args[0] else { unreachable!() };
                write!(f, "'{}'", escape_char(cp))
            }
            // UTF-8 sting
            Value::Con(c, args) if c == &Symbol::unicode_mk_scalar_string() && args.len() == 1 => {
                let Term::Val(Value::ArrayU8(ref s)) = args[0] else { unreachable!() };
                match s {
                    Slice::Empty => write!(f, "\"\""),
                    Slice::Some { arr, beg, end } => {
                        let bytes = &arr.borrow()[*beg..*end];
                        write!(f, "\"{}\"", escape_string(&decode_utf8(bytes)))
                    }
                }
            }
            Value::Con(c, args) => {
                let mut xs = Vec::with_capacity(1 + args.len());
                xs.push(c.pretty());
                for arg in args {
                    match arg {
                        Term::Clo(_) => {
                            xs.push(format!("({})", arg));
                        }
                        Term::Val(Value::Con(_, ys)) if ys.len() > 0 => {
                            xs.push(format!("({})", arg));
                        }
                        _ => {
                            xs.push(format!("{}", arg));
                        }
                    }
                }
                write!(f, "{}", xs.join(" "))
            }
            Value::Tuple(args) => {
                match args.len() {
                    0 => unreachable!(),
                    1 => write!(f, "({},)", args[0]),
                    n => {
                        let mut xs = Vec::with_capacity(n);
                        for arg in args {
                            xs.push(format!("{}", arg));
                        }
                        write!(f, "({})", xs.join(", "))
                    }
                }
            }
            Value::Record(ix, args) => {
                match ix.len() {
                    0 => write!(f, "@{{}}"),
                    n => {
                        let mut xs = Vec::with_capacity(n);
                        for (label, val) in ix.iter().zip(args.iter()) {
                            let label = PathComponent::Name(label.clone()).pretty();
                            xs.push(format!("{} = {}", label, val));
                        }
                        write!(f, "@{{ {} }}", xs.join(", "))
                    }
                }
            }

            Value::Array(s) => write!(f, "{}", s),
            Value::ArrayU8(s) => write!(f, "{}", s),
            Value::ArrayU16(s) => write!(f, "{}", s),
            Value::ArrayU32(s) => write!(f, "{}", s),
            Value::ArrayU64(s) => write!(f, "{}", s),
            Value::ArrayI64(s) => write!(f, "{}", s),

            Value::DynArray(buf) => write!(f, "{}", BufDipslay(buf)),
            Value::DynArrayU8(buf) => write!(f, "{}", BufDipslay(buf)),
            Value::DynArrayU16(buf) => write!(f, "{}", BufDipslay(buf)),
            Value::DynArrayU32(buf) => write!(f, "{}", BufDipslay(buf)),
            Value::DynArrayU64(buf) => write!(f, "{}", BufDipslay(buf)),
            Value::DynArrayI64(buf) => write!(f, "{}", BufDipslay(buf)),
        }
    }
}

impl <T: Clone + fmt::Display> fmt::Display for Slice<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Slice::Empty => {
                write!(f, "@[]")
            }
            Slice::Some { arr, beg, end } => {
                assert!(beg < end);
                let args = &arr.borrow()[*beg..*end];
                let mut xs = Vec::with_capacity(args.len());
                for arg in args {
                    xs.push(format!("{}", arg));
                }
                write!(f, "@[{}]", xs.join(", "))
            }
        }
    }
}

struct BufDipslay<'a, T>(&'a Buf<T>);

impl <T: Clone + fmt::Display> fmt::Display for BufDipslay<'_, T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let args = &self.0.borrow()[..];
        let mut xs = Vec::with_capacity(args.len());
        for arg in args {
            xs.push(format!("{}", arg));
        }
        write!(f, "@![{}]", xs.join(", "))
    }
}

impl fmt::Display for Term {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Term::Clo(c) => write!(f, "{}", c),
            Term::Val(v) => write!(f, "{}", v),
        }
    }
}

impl Code {
    fn enclose(&self) -> String {
        match self {
            Code::App(_, _)    |
            Code::Lam(_)       |
            // Code::Match(_, _)  |
            // Code::For(_, _, _) |
            // Code::Let(_, _)    |
            Code::LetRec(_, _) => {
                format!("({})", self)
            }
            _ => {
                format!("{}", self)
            }
        }
    }
}

impl fmt::Display for Code {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Code::Lam(e) => {
                write!(f, "λ.{}", e)
            }
            Code::Builtin(b) => {
                write!(f, "<builtin({:?})>", b)
            }
            Code::GlobalVar(s) => {
                write!(f, "{}", s.pretty())
            }
            Code::Var(v) => {
                write!(f, "?{}", v)
            }
            Code::App(fun, x) => {
                match **fun {
                    Code::App(_, _) => {
                        write!(f, "{} {}", fun, x.enclose())
                    }
                    _ => {
                        write!(f, "{} {}", fun.enclose(), x.enclose())
                    }
                }
            }
            // Code::Match(scrut, arms) => {
            //     let mut xs = Vec::with_capacity(arms.len());
            //     for (p, e) in arms {
            //         xs.push(format!("  {} => {}", p, e));
            //     }
            //     write!(f, "match ({}) {{\n{}\n}}", scrut, xs.join(",\n"))
            // }
            Code::For => {
                write!(f, "<for-loop>")
            }
            // Code::IndexAccess(a, e) => {
            //     write!(f, "{}[{}]", a.enclose(), e)
            // }
            // Code::TupleAccess(t, i) => {
            //     write!(f, "{}.{}", t.enclose(), i)
            // }
            // Code::FieldAccess(r, label) => {
            //     let label = PathComponent::Name(label.clone()).pretty();
            //     write!(f, "{}.{}", r.enclose(), label)
            // }
            // Code::Let(x, e) => {
            //     write!(f, "let ? = {} in\n{}", x, e)
            // }
            Code::LetRec(x, e) => {
                write!(f, "let rec ? = {} in\n{}", x, e)
            }
            Code::Lit(x) => {
                write!(f, "{}", x)
            }
            Code::Con(c, arity) => {
                write!(f, "<Con({}, {})>", c.pretty(), arity)
            }
            Code::Array(arity) => {
                write!(f, "<Array({})>", arity)
            }
            Code::ArrayU8(arity) => {
                write!(f, "<ArrayU8({})>", arity)
            }
            Code::ArrayU16(arity) => {
                write!(f, "<ArrayU16({})>", arity)
            }
            Code::ArrayU32(arity) => {
                write!(f, "<ArrayU32({})>", arity)
            }
            Code::ArrayU64(arity) => {
                write!(f, "<ArrayU64({})>", arity)
            }
            Code::ArrayI64(arity) => {
                write!(f, "<ArrayI64({})>", arity)
            }
            Code::Tuple(arity) => {
                write!(f, "<Tuple({})>", arity)
            }
            Code::Record(ix) => {
                let ix: Vec<_> = ix.iter().map(|label| PathComponent::Name(label.clone()).pretty()).collect();
                write!(f, "<Record({})>", ix.join(", "))
            }

            _ => {
                write!(f, "<continuation>")
            }
        }
    }
}

impl fmt::Display for Closure {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.code {
            Code::Con(c, arity) => {
                let mut xs = Vec::with_capacity(1 + arity);
                xs.push(c.pretty());
                for arg in self.env.iter() {
                    let x = arg.borrow().clone();
                    match &x {
                        Term::Val(v) => {
                            xs.push(format!("{}", v));
                        }
                        Term::Clo(c) => match &c.code {
                            Code::Con(_, arity) if *arity > 0 => {
                                xs.push(format!("({})", x));
                            }
                            _ => {
                                xs.push(format!("{}", x));
                            }
                        }
                    }
                }
                write!(f, "{}", xs.join(" "))
            }
            Code::Tuple(arity) => {
                match arity {
                    0 => unreachable!(),
                    1 => write!(f, "({},)", self.env[0].borrow()),
                    _ => {
                        let mut xs = Vec::with_capacity(*arity);
                        for arg in self.env.iter() {
                            xs.push(format!("{}", arg.borrow()))
                        }
                        write!(f, "({})", xs.join(", "))
                    }
                }
            }
            Code::Record(ix) => {
                match ix.len() {
                    0 => write!(f, "@{{}}"),
                    n => {
                        let mut xs = Vec::with_capacity(n);
                        for (label, val) in ix.iter().zip(self.env.iter()) {
                            xs.push(format!("{} = {}", label, val.borrow()));
                        }
                        write!(f, "@{{ {} }}", xs.join(", "))
                    }
                }
            }
            other => {
                write!(f, "{}", other)
            }
        }
    }
}
