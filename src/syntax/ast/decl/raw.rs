use crate::source::SourceSpan;
use std::fmt;
use crate::module::Symbol;
use crate::syntax::ast::{Expr, NameOccurrence};
use std::collections::HashSet;

// ----------------------------------------------
/// パース直後の型定義（まだ型変数は名前のまま）
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct RawTypeDef {
    /// 代数的データ型 (sum type)
    pub name: String,              // 型名 (例: "Option")
    pub name_span: Option<SourceSpan>,
    pub params: Vec<RawTypeParam>,
    pub variants: Vec<RawVariant>, // バリアント群
}

impl fmt::Debug for RawTypeDef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("RawTypeDef")
            .field("name", &self.name)
            .field("params", &self.params)
            .field("variants", &self.variants)
            .finish()
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct RawTypeParam {
    pub name: String,
    pub span: Option<SourceSpan>,
}

impl RawTypeParam {
    pub fn new(name: String) -> Self {
        Self { name, span: None }
    }
}

impl fmt::Debug for RawTypeParam {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.name, f)
    }
}

/// バリアント(データ構築子)定義
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct RawVariant {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub body: RawVariantBody,
}

impl RawVariant {
    pub fn new(body: RawVariantBody) -> Self {
        Self { span: None, name_span: None, body }
    }
}

impl fmt::Debug for RawVariant {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.body, f)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum RawVariantBody {
    /// 単位バリアント (例: None)
    Unit(String),

    /// タプルバリアント (例: Some a)
    Tuple(String, Vec<RawType>),
}

/// 型式（まだ名前ベース）
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct RawType {
    pub span: Option<SourceSpan>,
    pub body: RawTypeBody,
}

impl RawType {
    pub fn new(body: RawTypeBody) -> Self {
        Self { span: None, body }
    }

    pub(crate) fn with_span(mut self, span: SourceSpan) -> Self {
        self.span = Some(span);
        self
    }
}

// Preserve the representation used by declaration display.
impl fmt::Debug for RawType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.body, f)
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct RawTypeField {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub name: String,
    pub ty: RawType,
}

impl RawTypeField {
    pub fn new(name: String, ty: RawType) -> Self {
        Self { span: None, name_span: None, name, ty }
    }
}

impl fmt::Debug for RawTypeField {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&(&self.name, &self.ty), f)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum RawTypeBody {
    /// 型変数 (例: "a")
    VarName(NameOccurrence<String>),

    /// 型コンストラクタ (例: "Int", "Option")
    ConName(NameOccurrence<Symbol>),

    /// 型適用 (例: "Option a", "Result a b")
    App(Box<RawType>, Box<RawType>),

    /// 関数型 (例: "a -> b")
    Fun(Box<RawType>, Box<RawType>),

    /// Internal procedure signature.
    Proc(Vec<RawType>, Box<RawType>),

    /// 配列型 (例: "@[]", "@[a]")
    Array(Box<RawType>),

    /// タプル型 (例: "(a,)", "(a, b)")
    Tuple(Vec<RawType>),

    /// レコード型 (例; "@{x:a, y:b}")
    Record(Vec<RawTypeField>),
}

// ----------------------------------------------
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct RawTrait {
    pub name: String,
    pub name_span: Option<SourceSpan>,
    pub params: Vec<RawTypeParam>,
    pub members: Vec<RawTraitMember>,
}

impl fmt::Debug for RawTrait {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("RawTrait")
            .field("name", &self.name)
            .field("params", &self.params)
            .field("members", &self.members)
            .finish()
    }
}


impl RawTrait {
    /// Head parameters must occur somewhere in the collection of member types.
    pub fn missing_parameters(&self) -> Vec<String> {
        fn collect(ty: &RawType, names: &mut HashSet<String>) {
            match &ty.body {
                RawTypeBody::VarName(name) => { names.insert(name.value.clone()); }
                RawTypeBody::ConName(_) => {}
                RawTypeBody::App(a, b) | RawTypeBody::Fun(a, b) => {
                    collect(a, names);
                    collect(b, names);
                }
                RawTypeBody::Proc(args, result) => {
                    for arg in args {
                        collect(arg, names);
                    }
                    collect(result, names);
                }
                RawTypeBody::Array(ty) => collect(ty, names),
                RawTypeBody::Tuple(types) => {
                    for ty in types { collect(ty, names); }
                }
                RawTypeBody::Record(fields) => {
                    for field in fields { collect(&field.ty, names); }
                }
            }
        }

        let mut used = HashSet::new();
        for member in &self.members {
            collect(&member.ty, &mut used);
        }
        self.params.iter().filter(|param| !used.contains(&param.name))
            .map(|param| param.name.clone()).collect()
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct RawTraitMember {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub name: String,
    pub ty: Box<RawType>,
}

impl RawTraitMember {
    pub fn new(name: String, ty: Box<RawType>) -> Self {
        Self { span: None, name_span: None, name, ty }
    }
}

impl fmt::Debug for RawTraitMember {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("RawTraitMember")
            .field("name", &self.name)
            .field("ty", &self.ty)
            .finish()
    }
}


// ----------------------------------------------
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct RawImpl {
    pub head: RawTraitHead,
    pub members: Vec<RawImplMember>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct RawImplMember {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub name: String,
    pub expr: Box<Expr>,
}

impl RawImplMember {
    pub fn new(name: String, expr: Box<Expr>) -> Self {
        Self { span: None, name_span: None, name, expr }
    }
}

impl fmt::Debug for RawImplMember {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("RawImplMember")
            .field("name", &self.name)
            .field("expr", &self.expr)
            .finish()
    }
}


#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum ImplValidationError {
    Arity { expected: usize, actual: usize },
    UnknownMember(String),
    DuplicateMember(String),
    MissingMembers(Vec<String>),
}

impl std::fmt::Display for ImplValidationError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Arity { expected, actual } => write!(f, "expected {expected} type arguments, got {actual}"),
            Self::UnknownMember(name) => write!(f, "unknown member `{name}`"),
            Self::DuplicateMember(name) => write!(f, "duplicate member `{name}`"),
            Self::MissingMembers(names) => write!(f, "missing members: {}", names.join(", ")),
        }
    }
}

impl RawImpl {
    pub fn validate_signature(
        &self,
        arity: usize,
        members: &[String],
    ) -> Result<(), ImplValidationError> {
        if self.head.params.len() != arity {
            return Err(ImplValidationError::Arity { expected: arity, actual: self.head.params.len() });
        }
        let mut seen = HashSet::new();
        for member in &self.members {
            if !seen.insert(member.name.as_str()) {
                return Err(ImplValidationError::DuplicateMember(member.name.clone()));
            }
            if !members.contains(&member.name) {
                return Err(ImplValidationError::UnknownMember(member.name.clone()));
            }
        }
        let missing: Vec<_> = members.iter()
            .filter(|name| !seen.contains(name.as_str()))
            .cloned()
            .collect();
        if !missing.is_empty() {
            return Err(ImplValidationError::MissingMembers(missing));
        }
        Ok(())
    }
}

impl fmt::Debug for RawImpl {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("RawImpl")
            .field("name", &self.head.name)
            .field("params", &self.head.params)
            .field("members", &self.members)
            .finish()
    }
}

// ----------------------------------------------
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct RawStarlet {
    pub name: String,
    pub name_span: Option<SourceSpan>,
    pub expr: Box<Expr>,
}

impl fmt::Debug for RawStarlet {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("RawStarlet")
            .field("name", &self.name)
            .field("expr", &self.expr)
            .finish()
    }
}

// ----------------------------------------------
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct RawTraitHead {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub name: Symbol,           // trait name (ex. Eq)
    pub params: Vec<RawType>,   // instance type params (ex. [Int])
}

impl RawTraitHead {
    pub fn new(name: Symbol, params: Vec<RawType>) -> Self {
        Self { span: None, name_span: None, name, params }
    }
}

impl fmt::Debug for RawTraitHead {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("RawTraitHead")
            .field("name", &self.name)
            .field("params", &self.params)
            .finish()
    }
}
