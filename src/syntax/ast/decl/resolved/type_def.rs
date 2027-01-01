use crate::source::SourceSpan;
use super::*;
use std::fmt;

// -------------------------------------------------------------
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct TypeDef {
    pub name: Symbol,           // Type constructor name of the ADT type
    pub name_span: Option<SourceSpan>,
    pub params: Vec<TypeParam>, // Type variables of the ADT type
    pub variants: Vec<Variant>, // Constructor variants
}

impl fmt::Debug for TypeDef {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("TypeDef")
            .field("name", &self.name)
            .field("params", &self.params)
            .field("variants", &self.variants)
            .finish()
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct TypeParam {
    pub id: TypeVarId,
    pub span: Option<SourceSpan>,
}

impl fmt::Debug for TypeParam {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.id, f)
    }
}

// -------------------------------------------------------------
#[derive(Clone, PartialEq, Eq, Hash)]
pub struct Variant {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub body: VariantBody,
}

impl fmt::Debug for Variant {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.body, f)
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum VariantBody {
    Unit(Symbol),               // ex. `None, `Nil`,
    Tuple(Symbol, Vec<VariantArg>), // ex. `Some a`, `Result a e`,
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct VariantArg {
    pub ty: Type,
    pub span: Option<SourceSpan>,
}

impl fmt::Debug for VariantArg {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.ty, f)
    }
}

impl Variant {
    pub fn name(&self) -> Symbol {
        match &self.body {
            VariantBody::Unit(n) | VariantBody::Tuple(n, _) => n.clone(),
        }
    }
    pub fn arity(&self) -> usize {
        match &self.body {
            VariantBody::Unit(_) => 0,
            VariantBody::Tuple(_, ts) => ts.len(),
        }
    }

    pub fn as_scheme(&self, type_name: &Symbol, params: &[TypeVarId]) -> TypeScheme {
        // 型コンストラクタ適用: Option a, Result a b, ...
        let mut applied = Type::Con(type_name.clone());
        for &p in params {
            let texpr1 = TypeExpr::Ty(applied);
            let texpr2 = TypeExpr::Ty(Type::Var(p));
            applied = Type::app(texpr1, texpr2);
        }

        // コンストラクタの型を構築
        let ctor_type = match &self.body {
            VariantBody::Unit(_) => applied,
            VariantBody::Tuple(_, elems) => {
                let mut t = applied;
                for arg in elems.iter().rev() {
                    t = Type::Fun(Box::new(arg.ty.clone()), Box::new(t));
                }
                t
            }
        };

        let params: Vec<Var> = params.iter().map(|v| Var::Ty(v.clone())).collect();

        TypeScheme::poly(params, ctor_type)
    }
}
