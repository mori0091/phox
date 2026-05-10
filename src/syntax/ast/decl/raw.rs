use crate::module::Symbol;
use crate::syntax::ast::Expr;

// ----------------------------------------------
/// パース直後の型定義（まだ型変数は名前のまま）
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct RawTypeDef {
    /// 代数的データ型 (sum type)
    pub name: String,              // 型名 (例: "Option")
    pub params: Vec<String>,       // 型パラメータ名 (例: ["a"])
    pub variants: Vec<RawVariant>, // バリアント群
}

/// バリアント(データ構築子)定義
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum RawVariant {
    /// 単位バリアント (例: None)
    Unit(String),

    /// タプルバリアント (例: Some a)
    Tuple(String, Vec<RawType>),
}

/// 型式（まだ名前ベース）
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum RawType {
    /// 型変数 (例: "a")
    VarName(String),

    /// 型コンストラクタ (例: "Int", "Option")
    ConName(Symbol),

    /// 型適用 (例: "Option a", "Result a b")
    App(Box<RawType>, Box<RawType>),

    /// 関数型 (例: "a -> b")
    Fun(Box<RawType>, Box<RawType>),

    /// 配列型 (例: "@[]", "@[a]")
    Array(Box<RawType>),

    /// タプル型 (例: "(a,)", "(a, b)")
    Tuple(Vec<RawType>),

    /// レコード型 (例; "@{x:a, y:b}")
    Record(Vec<(String, RawType)>),

    /// procedure w/ or w/o side-effects
    Proc(Vec<RawType>, Box<RawType>),
}

// ----------------------------------------------
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct RawTrait {
    pub name: String,
    pub params: Vec<String>,
    pub members: Vec<RawTraitMember>,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct RawTraitMember{
    pub name: String,
    pub ty: Box<RawType>,
}

// ----------------------------------------------
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct RawImpl {
    pub name: Symbol,
    pub params: Vec<RawType>,
    pub members: Vec<RawImplMember>,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct RawImplMember {
    pub name: String,
    pub expr: Box<Expr>,
}

impl RawImpl {
    pub fn head(&self) -> RawTraitHead {
        RawTraitHead {
            name: self.name.clone(),
            params: self.params.clone(),
        }
    }
}

// ----------------------------------------------
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct RawStarlet {
    pub name: String,
    pub expr: Box<Expr>,
}

// ----------------------------------------------
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct RawTraitHead {
    pub name: Symbol,           // trait name (ex. Eq)
    pub params: Vec<RawType>,   // instance type params (ex. [Int])
}
