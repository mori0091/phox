use crate::source::SourceSpan;
use indexmap::IndexSet;
use std::fmt;

use super::*;

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct ResolvedTraitHead {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub head: TraitHead,
    /// Source ranges in the same order as `head.params`.
    pub arg_spans: Vec<Option<SourceSpan>>,
}

impl ResolvedTraitHead {
    pub fn new(head: TraitHead) -> Self {
        let arg_spans = vec![None; head.params.len()];
        Self { span: None, name_span: None, head, arg_spans }
    }

    fn with_head(&self, head: TraitHead) -> Self {
        Self { span: self.span, name_span: self.name_span, head, arg_spans: self.arg_spans.clone() }
    }
}

impl fmt::Debug for ResolvedTraitHead {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.head, f)
    }
}

impl fmt::Display for ResolvedTraitHead {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(&self.head, f)
    }
}

impl FreeVars for ResolvedTraitHead {
    fn free_vars(&self, ctx: &mut UnifiedContext, acc: &mut IndexSet<Var>) {
        self.head.free_vars(ctx, acc);
    }
}

impl Repr for ResolvedTraitHead {
    fn repr(&self, ctx: &mut UnifiedContext) -> Self {
        self.with_head(self.head.repr(ctx))
    }
}

impl ApplySubst for ResolvedTraitHead {
    fn apply_subst(&self, subst: &Subst) -> Self {
        self.with_head(self.head.apply_subst(subst))
    }
}

impl RenameForPretty for ResolvedTraitHead {
    fn rename_var(&self, map: &mut VarNameMap) -> Self {
        self.with_head(self.head.rename_var(map))
    }
}

impl Pretty for ResolvedTraitHead {
    fn pretty(&self) -> String {
        self.head.pretty()
    }
}

// ----------------------------------------------
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct NamedImpl {
    pub head: ResolvedTraitHead,
    pub members: Vec<NamedImplMember>,
}

// ----------------------------------------------
#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct TypedImpl {
    pub head: ResolvedTraitHead,
    pub members: Vec<TypedImplMember>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct NamedImplMember {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub name: Symbol,
    pub expr: Expr,
}

impl fmt::Debug for NamedImplMember {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&(&self.name, &self.expr), f)
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct TypedImplMember {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub name: Symbol,
    pub expr: Expr,
    pub ty: Type,
}

impl fmt::Debug for TypedImplMember {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&(&self.name, &self.expr, &self.ty), f)
    }
}

impl TypedImplMember {
    pub fn new(name: Symbol, expr: Expr, ty: Type) -> Self {
        Self { span: None, name_span: None, name, expr, ty }
    }
}

// ----------------------------------------------
pub type ImplScheme = Scheme<TypedImpl>;

pub type ImplTemplate = SchemeTemplate<TypedImpl>;

// ----------------------------------------------
// FreeTypeVars
impl FreeVars for TypedImpl {
    fn free_vars(&self, ctx: &mut UnifiedContext, acc: &mut IndexSet<Var>) {
        self.head.free_vars(ctx, acc);
        for member in &self.members {
            member.expr.free_vars(ctx, acc);
            member.ty.free_vars(ctx, acc);
        }
    }
}

// ----------------------------------------------
// Repr
impl Repr for TypedImpl {
    fn repr(&self, ctx: &mut UnifiedContext) -> Self {
        let head = self.head.repr(ctx);
        let members = self.members.iter().map(|member| TypedImplMember {
            span: member.span,
            name_span: member.name_span,
            name: member.name.clone(),
            expr: member.expr.repr(ctx),
            ty: member.ty.repr(ctx),
        }).collect();
        TypedImpl { head, members }
    }
}

// ----------------------------------------------
// ApplySubst
impl ApplySubst for TypedImpl {
    fn apply_subst(&self, subst: &Subst) -> Self {
        let head = self.head.apply_subst(subst);
        let members = self.members.iter().map(|member| TypedImplMember {
            span: member.span,
            name_span: member.name_span,
            name: member.name.clone(),
            expr: member.expr.apply_subst(subst),
            ty: member.ty.apply_subst(subst),
        }).collect();
        TypedImpl { head, members }
    }
}

// ----------------------------------------------
// RenameForPretty
impl RenameForPretty for TypedImpl {
    fn rename_var(&self, map: &mut VarNameMap) -> Self {
        let head = self.head.rename_var(map);
        let members = self.members.iter().map(|member| TypedImplMember {
            span: member.span,
            name_span: member.name_span,
            name: member.name.clone(),
            expr: member.expr.rename_var(map),
            ty: member.ty.rename_var(map),
        }).collect();
        TypedImpl { head, members }
    }
}

// ----------------------------------------------
// Pretty
impl Pretty for TypedImpl {
    fn pretty(&self) -> String {
        self.rename_var(&mut VarNameMap::new()).to_string()
    }
}

// ----------------------------------------------
// fmt::Display
impl fmt::Display for TypedImpl {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        writeln!(f, "impl {} {{", self.head)?;
        for TypedImplMember { name, expr, ty, .. } in &self.members {
            writeln!(f, "  {} : {};", name.pretty(), ty)?;
            writeln!(f, "  {} = {};", name.pretty(), expr)?;
        }
        write!(f, "}}")
    }
}

// ----------------------------------------------
// Pretty
// impl Pretty for Scheme<TypedImpl> {
//     fn pretty(&self) -> String {
impl Scheme<TypedImpl> {
    pub fn pretty(&self) -> String {
        let (head, _) = self.pretty_format();
        head
    }

    pub fn prettry_all(&self) -> String {
        let (head, body) = self.pretty_format();
        format!("{} {}", head, body)
    }

    pub fn pretty_format(&self) -> (String, String) {
        let (vars, requires, typed_impl) = self.pretty_componets();
        let vars =
            if vars.is_empty() {
                "".to_string()
            } else {
                format!("∀ {}. ", vars.join(" "))
            }
        ;

        let head = if requires.is_empty() {
            format!("{}impl {}", vars, typed_impl.head.pretty())
        }
        else {
            format!("{}impl {} {}", vars, typed_impl.head.pretty(), requires.pretty())
        };

        let mut xs = Vec::new();
        xs.push(format!("{{"));
        for TypedImplMember { name, expr, ty, .. } in &typed_impl.members {
            xs.push(format!("  {} : {};", name.pretty(), ty.pretty()));
            xs.push(format!("  {} = {};", name.pretty(), expr));
        }
        xs.push(format!("}}"));
        let body = xs.join("\n");

        (head, body)
    }

    pub fn pretty_componets(&self) -> (Vec<String>, ConstraintSet, TypedImpl) {
        // 量化変数に a, b, c... を割り当てる
        let mut map = VarNameMap::new();
        for (i, v) in self.vars.iter().enumerate() {
            let ch = (b'a' + i as u8) as char;
            map.insert(*v, ch.to_string());
        }

        let requires = self.constraints.rename_var(&mut map);
        let typed_impl = self.target.rename_var(&mut map);

        let mut vars: Vec<String> = map.into_values().collect();
        vars.sort();

        (vars, requires, typed_impl)
    }
}

impl Scheme<TypedImpl> {
    pub fn get_member_scheme(&self, symbol: &Symbol) -> Option<Scheme<Type>> {
        match self.target.members.iter().find(|member| &member.name == symbol) {
            Some(member) => {
                let mut sch = Scheme::new(self.vars.clone(), self.constraints.clone(), member.ty.clone());
                sch.constraints.primary = Some(Box::new(self.target.head.head.clone()));
                Some(sch)
            }
            None => None,
        }
    }
}
