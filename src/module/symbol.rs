use super::{Path, PathComponent};

/// One declaration occurrence in a declaration-index snapshot.
/// Occurrence numbers can have gaps when a submission is rolled back.
#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct DeclarationId {
    pub module: Path,
    pub occurrence: usize,
}

#[derive(Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Symbol {
    Unresolved(Path),   // `foo`, `foo::Foo`
    Local(String),      // `map`, `foo`, `bar`
    /// A trait member whose implementation may be selected during type inference.
    Method(String),
    /// Candidates for a method or Starlet reference, attached to its AST node.
    WithCandidates {
        symbol: Box<Symbol>,
        declarations: Vec<DeclarationId>,
    },
    Unique(Path),       // `::foo::bar`
}

impl Symbol {
    pub fn unresolved<S: Into<String>>(name: S) -> Self {
        Symbol::Unresolved(Path::relative(vec![name.into()]))
    }
    pub fn local<S: Into<String>>(name: S) -> Self {
        Symbol::Local(name.into())
    }
    /// Symbol used for trait member type schemes.
    pub fn trait_member<S: Into<String>>(name: S) -> Self {
        Symbol::local(name)
    }
    // === for premitive type ===
    pub fn unit() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "()"]))
    }
    pub fn bool_() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "Bool"]))
    }
    pub fn int() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "Int"]))
    }
    pub fn u8_() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "u8"]))
    }
    pub fn u16_() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "u16"]))
    }
    pub fn u32_() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "u32"]))
    }
    pub fn u64_() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "u64"]))
    }
    pub fn array() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "@[]"]))
    }

    // === for primitive strings ===
    // --- type constructors ---
    pub fn str_() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "Str"]))
    }
    pub fn unicode_scalar_value() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "unicode", "ScalarValue"]))
    }
    pub fn unicode_scalar_string() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "unicode", "ScalarString"]))
    }
    // --- constructors ---
    pub fn unicode_mk_scalar_value() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "unicode", "MkScalarValue"]))
    }
    pub fn unicode_mk_scalar_string() -> Symbol {
        Symbol::Unique(Path::absolute(vec!["core", "unicode", "MkScalarString"]))
    }
}

impl std::fmt::Debug for Symbol {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Symbol::Unresolved(path) => {
                write!(f, "Unresolved({})", path)
            }
            Symbol::Local(name) => {
                write!(f, "Local({})", name)
            }
            Symbol::Method(name) => {
                write!(f, "Method({})", name)
            }
            Symbol::WithCandidates { symbol, declarations } => {
                write!(f, "WithCandidates({:?}, {:?})", symbol, declarations)
            }
            Symbol::Unique(path) => {
                write!(f, "Unique({})", path)
            }
        }
    }
}

impl std::fmt::Display for Symbol {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Symbol::Unresolved(path) => {
                write!(f, "<unresolved {}>", path)
            }
            Symbol::Local(name) | Symbol::Method(name) => {
                write!(f, "{}", name)
            }
            Symbol::WithCandidates { symbol, .. } => write!(f, "{}", symbol),
            Symbol::Unique(path) => {
                // write!(f, "{}", path)
                write!(f, "{}", path.last().unwrap().pretty())
            }
        }
    }
}

impl Symbol {
    pub fn pretty(&self) -> String {
        match self {
            Symbol::Local(name) | Symbol::Method(name) => {
                PathComponent::Name(name.to_string()).pretty()
            }
            Symbol::WithCandidates { symbol, .. } => symbol.pretty(),
            Symbol::Unique(path) => {
                path.last().unwrap().pretty()
                // path.pretty()
            }
            other => other.to_string()
        }
    }
}

impl Symbol {
    /// Qualified name
    pub fn qual(&self) -> String {
        match self {
            Symbol::Local(name) | Symbol::Method(name) => {
                PathComponent::Name(name.to_string()).pretty()
            }
            Symbol::WithCandidates { symbol, .. } => symbol.qual(),
            Symbol::Unique(path) => {
                path.pretty()
            }
            other => other.to_string()
        }
    }
}
