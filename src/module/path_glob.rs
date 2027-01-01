use crate::source::SourceSpan;
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum PathGlob {
    Absolute(PathGlobNode),     // `::foo::bar::{baz, quax::*}`
    Relative(PathGlobNode),     // `foo::bar::{baz, quax::*}`
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct PathGlobNode {
    pub span: Option<SourceSpan>,
    pub body: PathGlobNodeBody,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum PathGlobNodeBody {
    List(Vec<String>, PathGlobLeaf),      // `ab::cd::foo as bar`
    Tree(Vec<String>, Vec<PathGlobNode>), // `ab::cd::{foo, foo::bar}`
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub enum PathGlobLeaf {
    Elem {
        name: String,
        name_span: Option<SourceSpan>,
        alias: Option<ImportAlias>,
    },
    Wildcard {
        // The terminal's range, including when its enclosing branch has a prefix.
        span: Option<SourceSpan>,
    },
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct ImportAlias {
    pub name: String,
    pub name_span: Option<SourceSpan>,
}

// -------------------------------------------------------------
use crate::module::{Path, PathComponent};

impl PathGlob {
    pub fn flatten(&self) -> Vec<(String, Path)> {
        match self {
            PathGlob::Absolute(tree) => tree.flatten()
                .into_iter()
                .map(|(a, p)| match p {
                    Path::Relative(xs) => (a, Path::Absolute(xs)),
                    p => (a, p),
                })
                .collect(),
            PathGlob::Relative(tree) => tree.flatten(),
        }
    }
}

impl PathGlobNode {
    pub fn new(body: PathGlobNodeBody) -> Self {
        Self { span: None, body }
    }

    pub fn flatten(&self) -> Vec<(String, Path)> {
        match &self.body {
            PathGlobNodeBody::List(ps, leaf) => match leaf {
                PathGlobLeaf::Elem { name, alias, .. } => {
                    let alias = alias.as_ref().map_or_else(|| name.clone(), |alias| alias.name.clone());
                    let mut ps = ps.clone();
                    ps.push(name.clone());
                    vec![(alias, Path::relative(ps))]
                }
                PathGlobLeaf::Wildcard { .. } => {
                    let mut ps = ps
                        .iter()
                        .map(|s| PathComponent::Name(s.clone()))
                        .collect::<Vec<_>>();
                    ps.push(PathComponent::Wildcard);
                    vec![("<wildcard>".to_string(), Path::Relative(ps))]
                }
            },
            PathGlobNodeBody::Tree(ps, nodes) => nodes
                .iter()
                .flat_map(|node| {
                    node.flatten().into_iter().map(|(a, p)| {
                        let p = match p {
                            Path::Relative(xs) => {
                                let mut xss = ps
                                    .iter()
                                    .map(|s| PathComponent::Name(s.clone()))
                                    .collect::<Vec<_>>();
                                xss.extend(xs);
                                Path::Relative(xss)
                            }
                            Path::Absolute(_) => p,
                        };
                        (a, p)
                    })
                })
                .collect(),
        }
    }
}

// -------------------------------------------------------------
use std::fmt;

impl fmt::Display for PathGlob {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            PathGlob::Absolute(p) => write!(f, "::{}", p),
            PathGlob::Relative(p) => write!(f, "{}", p),
        }
    }
}

impl fmt::Display for PathGlobNode {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.body {
            PathGlobNodeBody::List(ps, leaf) => {
                if ps.is_empty() {
                    write!(f, "{}", leaf)
                }
                else {
                    let s = ps.iter().map(|x| x.to_string()).collect::<Vec<_>>();
                    write!(f, "{}::{}", s.join("::"), leaf)
                }
            }
            PathGlobNodeBody::Tree(ps, tree) => {
                let t = tree.iter().map(|x| x.to_string()).collect::<Vec<_>>();
                if ps.is_empty() {
                    write!(f, "{{{}}}", t.join(", "))
                }
                else {
                    let s = ps.iter().map(|x| x.to_string()).collect::<Vec<_>>();
                    write!(f, "{}::{{{}}}", s.join("::"), t.join(", "))
                }
            }
        }
    }
}

use crate::module::Symbol;

impl fmt::Display for PathGlobLeaf {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            PathGlobLeaf::Elem { name, alias, .. } => {
                let p = Symbol::Local(name.clone());
                match alias {
                    None => write!(f, "{}", p.pretty()),
                    Some(alias) => {
                        let alias = Symbol::Local(alias.name.clone());
                        write!(f, "{} as {}", p.pretty(), alias.pretty())
                    }
                }
            }
            PathGlobLeaf::Wildcard { .. } => {
                write!(f, "*")
            }
        }
    }
}

impl fmt::Debug for PathGlobNode {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.body, f)
    }
}

impl fmt::Debug for PathGlobLeaf {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Elem { name, alias, .. } => f.debug_tuple("Elem").field(name).field(alias).finish(),
            Self::Wildcard { .. } => f.write_str("Wildcard"),
        }
    }
}

impl fmt::Debug for ImportAlias {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.name, f)
    }
}
