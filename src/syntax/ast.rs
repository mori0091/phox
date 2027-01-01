use crate::source::SourceSpan;
use std::fmt;

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct NameOccurrence<T> {
    pub value: T,
    pub span: Option<SourceSpan>,
}

impl<T> NameOccurrence<T> {
    pub fn new(value: T) -> Self {
        Self { value, span: None }
    }

    pub(crate) fn at(value: T, span: SourceSpan) -> Self {
        Self { value, span: Some(span) }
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

pub use crate::runtime::Lit;
