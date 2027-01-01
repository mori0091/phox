use crate::source::SourceSpan;
use std::fmt;

mod raw;
pub use raw::*;

mod resolved;
pub use resolved::*;

use crate::module::*;
use crate::typesys::*;
use super::*;

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct ModuleDecl {
    pub name: String,
    pub name_span: Option<SourceSpan>,
    pub body_span: Option<SourceSpan>,
    pub items: Option<Vec<Item>>,
}

impl fmt::Debug for ModuleDecl {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("ModuleDecl")
            .field("name", &self.name)
            .field("items", &self.items)
            .finish()
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub enum Decl {
    Mod(ModuleDecl), // `mod bar;`
    Use(PathGlob),              // `use ::foo::bar;`

    RawType(RawTypeDef),        // parsed, "raw" type decl.
    NamedType(TypeDef),         // resolved, "named" type decl.

    Trait(RawTrait),            // parsed, "raw" trait decl.

    RawImpl(RawImpl),           // parsed, "raw" impl decl.
    NamedImpl(NamedImpl),       // resolved, "named" impl decl.
    SchImpl(Scheme<TypedImpl>), // resolved, "annotated" impl decl.

    RawStarlet(RawStarlet),           // parsed, "raw" *let decl.
    NamedStarlet(NamedStarlet),       // resolved, "named" *let decl.
    SchStarlet(Scheme<TypedStarlet>), // resolved, "annotated" *let decl.
}

impl fmt::Debug for Decl {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Mod(module) => f.debug_tuple("Mod").field(&module.name).field(&module.items).finish(),
            Self::Use(value) => f.debug_tuple("Use").field(value).finish(),
            Self::RawType(value) => f.debug_tuple("RawType").field(value).finish(),
            Self::NamedType(value) => f.debug_tuple("NamedType").field(value).finish(),
            Self::Trait(value) => f.debug_tuple("Trait").field(value).finish(),
            Self::RawImpl(value) => f.debug_tuple("RawImpl").field(value).finish(),
            Self::NamedImpl(value) => f.debug_tuple("NamedImpl").field(value).finish(),
            Self::SchImpl(value) => f.debug_tuple("SchImpl").field(value).finish(),
            Self::RawStarlet(value) => f.debug_tuple("RawStarlet").field(value).finish(),
            Self::NamedStarlet(value) => f.debug_tuple("NamedStarlet").field(value).finish(),
            Self::SchStarlet(value) => f.debug_tuple("SchStarlet").field(value).finish(),
        }
    }
}

impl fmt::Display for Decl {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Decl::Mod(ModuleDecl { name, items, .. }) => {
                if let Some(items) = items {
                    let s: Vec<String> = items.iter()
                        .map(|item| format!("  {};\n", item))
                        .collect();
                    write!(f, "mod {} {{\n{}\n}}", name, s.join("\n"))
                }
                else {
                    write!(f, "mod {}", name)
                }
            },
            Decl::Use(p)       => write!(f, "use {}", p),

            Decl::RawType(raw) => write!(f, "{:?}", raw),
            Decl::NamedType(named) => write!(f, "{:?}", named),

            Decl::Trait(raw) => write!(f, "{:?}", raw),

            Decl::RawImpl(raw) => write!(f, "{:?}", raw),
            Decl::NamedImpl(named) => write!(f, "{:?}", named),
            Decl::SchImpl(scheme) => write!(f, "{:?}", scheme),

            Decl::RawStarlet(raw) => write!(f, "{:?}", raw),
            Decl::NamedStarlet(named) => write!(f, "{:?}", named),
            Decl::SchStarlet(scheme) => write!(f, "{:?}", scheme),
        }
    }
}
