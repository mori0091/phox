use std::fmt;

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct NameOccurrence<T> {
    pub value: T,
    pub span: (usize, usize),
}

impl<T> NameOccurrence<T> {
    pub fn new(value: T) -> Self {
        Self { value, span: (0, 0) }
    }

    pub(crate) fn at(value: T, start: usize, end: usize) -> Self {
        Self { value, span: (start, end) }
    }
}

impl<T: fmt::Debug> fmt::Debug for NameOccurrence<T> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.value, f)
    }
}

mod top;
pub use top::Program;

mod item;
pub use item::*;

mod decl;
pub use decl::*;

mod stmt;
pub use stmt::Stmt;

mod expr;
pub use expr::*;

mod pat;
pub use pat::*;

mod lit;
pub use lit::Lit;
