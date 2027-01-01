use crate::source::SourceSpan;
use indexmap::IndexSet;
use std::fmt;

use super::*;
use crate::typesys::*;
use crate::module::*;
use crate::runtime::*;

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct TypeAnnotation {
    pub span: Option<SourceSpan>,
    pub body: TypeAnnotationBody,
}

impl TypeAnnotation {
    pub fn new(body: TypeAnnotationBody) -> Self {
        Self { span: None, body }
    }

    pub(crate) fn with_span(mut self, span: SourceSpan) -> Self {
        self.span = Some(span);
        self
    }
}

impl fmt::Debug for TypeAnnotation {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.body, f)
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum TypeAnnotationBody {
    Raw(RawType),
    Named(Type),
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum OverloadState {
    Pending(OverloadSiteId),
    MethodHead(TraitHead),
    TraitRecord,
}

impl FreeVars for OverloadState {
    fn free_vars(&self, ctx: &mut UnifiedContext, acc: &mut IndexSet<Var>) {
        match self {
            Self::MethodHead(head) => head.free_vars(ctx, acc),
            _ => {}
        }
    }
}

impl Repr for OverloadState {
    fn repr(&self, ctx: &mut UnifiedContext) -> Self {
        match self {
            Self::Pending(site) => Self::Pending(*site),
            Self::MethodHead(head) => Self::MethodHead(head.repr(ctx)),
            Self::TraitRecord => Self::TraitRecord,
        }
    }
}

impl ApplySubst for OverloadState {
    fn apply_subst(&self, subst: &Subst) -> Self {
        match self {
            Self::Pending(site) => Self::Pending(*site),
            Self::MethodHead(head) => Self::MethodHead(head.apply_subst(subst)),
            Self::TraitRecord => Self::TraitRecord,
        }
    }
}

impl RenameForPretty for OverloadState {
    fn rename_var(&self, map: &mut VarNameMap) -> Self {
        match self {
            Self::Pending(site) => Self::Pending(*site),
            Self::MethodHead(head) => Self::MethodHead(head.rename_var(map)),
            Self::TraitRecord => Self::TraitRecord,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Purity {
    Pure,
    Impure,
}

impl Purity {
    /// Aggregate evaluated children. An unanalysed child cannot establish purity.
    pub(crate) fn combine(left: Option<Self>, right: Option<Self>) -> Option<Self> {
        match (left, right) {
            (Some(Self::Impure), _) | (_, Some(Self::Impure)) => Some(Self::Impure),
            (Some(Self::Pure), Some(Self::Pure)) => Some(Self::Pure),
            _ => None,
        }
    }

    /// Preserve analysis when replacing the representation of the same expression.
    pub(crate) fn after_replacement(original: Option<Self>, replacement: Option<Self>) -> Option<Self> {
        if replacement == Some(Self::Impure) {
            replacement
        } else {
            original.or(replacement)
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Expr {
    pub span: Option<SourceSpan>,
    pub body: ExprBody,
    pub ty: Option<Type>,
    pub ty_annotated: Option<TypeAnnotation>,
    /// Temporary inference site, inferred method head, or trait-record marker.
    pub overload: Option<OverloadState>,
    /// None before analysis or for non-evaluated procedure syntax.
    pub purity: Option<Purity>,
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct MatchArm {
    pub span: Option<SourceSpan>,
    pub pat: Pat,
    pub expr: Expr,
}

impl MatchArm {
    pub fn new(pat: Pat, expr: Expr) -> Self {
        Self { span: None, pat, expr }
    }

    pub(crate) fn with_span(mut self, span: SourceSpan) -> Self {
        self.span = Some(span);
        self
    }
}

// Declaration display can expose arms through derived Debug on its bodies.
impl fmt::Debug for MatchArm {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&(&self.pat, &self.expr), f)
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct ExprField {
    pub span: Option<SourceSpan>,
    pub name_span: Option<SourceSpan>,
    pub name: String,
    pub value: Expr,
}

impl ExprField {
    pub fn new(name: String, value: Expr) -> Self {
        Self { span: None, name_span: None, name, value }
    }
}

impl fmt::Debug for ExprField {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&(&self.name, &self.value), f)
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct FieldSelector {
    pub name: String,
    pub span: Option<SourceSpan>,
}

impl fmt::Debug for FieldSelector {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.name, f)
    }
}

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct TupleSelector {
    pub index: usize,
    pub span: Option<SourceSpan>,
}

impl fmt::Debug for TupleSelector {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(&self.index, f)
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub enum ExprBody {
    Lit(Lit),
    Abs(Pat, Box<Expr>),
    Builtin(Builtin),
    Con(NameOccurrence<Symbol>, Vec<Expr>),
    Array(Vec<Expr>),             // ex. `@[1,2,3]`
    Tuple(Vec<Expr>),             // ex. `(1,)`, `(1, true, ())`
    RawTraitRecord(RawTraitHead), // ex. `@{ Eq Int }`
    TraitRecord(ResolvedTraitHead),       //
    Record(Vec<ExprField>),  // ex. `@{ x:a, y:b }`

    Var(NameOccurrence<Symbol>),
    App(Box<Expr>, Box<Expr>),
    Proc(Vec<Pat>, Box<Expr>),
    ProcCall(Box<Expr>, Vec<Expr>),
    If(Box<Expr>, Box<Expr>, Box<Expr>),
    Match(Box<Expr>, Vec<MatchArm>),
    Block(Vec<Item>),               // ex. `{stmt; stmt; expr; expr}`
    IndexAccess(Box<Expr>, Box<Expr>), // ex. `p.0`
    TupleAccess(Box<Expr>, TupleSelector),  // ex. `p.0`
    FieldAccess(Box<Expr>, FieldSelector), // ex. `p.x`
}

impl Expr {
    pub fn is_value(&self) -> bool {
        match &self.body {
            // values
            ExprBody::Lit(_)            => true,
            ExprBody::Abs(_, _)         => true,
            ExprBody::Builtin(_)        => true,
            ExprBody::Con(_, _)         => true,
            ExprBody::Array(_)          => true,
            ExprBody::Tuple(_)          => true,
            ExprBody::RawTraitRecord(_) => true,
            ExprBody::TraitRecord(_)    => true,
            ExprBody::Record(_)         => true,

            // non-values (expr may be substituted by evaluation)
            ExprBody::Var(_)            => false,
            ExprBody::App(_, _)         => false,
            ExprBody::Proc(_, _) | ExprBody::ProcCall(_, _) => false,
            ExprBody::If(_, _, _)       => false,
            ExprBody::Match(_, _)       => false,
            ExprBody::Block(_)          => false,
            ExprBody::IndexAccess(_, _) => false,
            ExprBody::TupleAccess(_, _) => false,
            ExprBody::FieldAccess(_, _) => false,
        }
    }
}

impl Expr {
    pub fn lit(x: Lit) -> Self {
        Expr::expr(ExprBody::Lit(x))
    }
    pub fn unit() -> Self {
        Expr::lit(Lit::Unit)
    }
    pub fn bool_(b: bool) -> Self {
        Expr::lit(Lit::Bool(b))
    }
    pub fn int(x: i64) -> Self {
        Expr::lit(Lit::Int(x))
    }
    pub fn u8_(x: u8) -> Self {
        Expr::lit(Lit::U8(x))
    }
    pub fn u32_(x: u32) -> Self {
        Expr::lit(Lit::U32(x))
    }
    pub fn unicode_scalar_value(cp: u32) -> Self {
        Expr::con(Symbol::unicode_mk_scalar_value(), vec![
            Expr::u32_(cp)
        ])
    }
    pub fn unicode_scalar_string(utf8: Vec<u8>) -> Self {
        Expr::con(Symbol::unicode_mk_scalar_string(), vec![
            Expr::array(utf8.into_iter().map(|x| Expr::u8_(x)).collect())
        ])
    }

    pub fn expr(e: ExprBody) -> Self {
        Expr { span:None, body: e, ty: None, ty_annotated: None, overload: None, purity: None }
    }
    pub fn local_var<S: Into<String>>(s: S) -> Self {
        Expr::expr(ExprBody::Var(NameOccurrence::new(Symbol::local(s))))
    }
    pub fn unresolved_var<S: Into<String>>(s: S) -> Self {
        Expr::expr(ExprBody::Var(NameOccurrence::new(Symbol::unresolved(s))))
    }
    pub(crate) fn var_at(symbol: Symbol, span: SourceSpan) -> Self {
        Expr::expr(ExprBody::Var(NameOccurrence::at(symbol, span))).with_span(span)
    }

    pub fn unresolved_qvar(path: Path) -> Self {
        Expr::expr(ExprBody::Var(NameOccurrence::new(Symbol::Unresolved(path))))
    }
    pub fn app(f: Expr, x: Expr) -> Self {
        Expr::expr(ExprBody::App(Box::new(f), Box::new(x)))
    }
    pub fn proc(params: Vec<Pat>, body: Expr) -> Self {
        Self::expr(ExprBody::Proc(params, Box::new(body)))
    }
    pub fn proc_call(callee: Expr, args: Vec<Expr>) -> Self {
        Self::expr(ExprBody::ProcCall(Box::new(callee), args))
    }
    pub(crate) fn with_span(mut self, span: SourceSpan) -> Self {
        self.span = Some(span);
        self
    }
    pub fn abs(pat: Pat, e: Expr) -> Self {
        Expr::expr(ExprBody::Abs(pat, Box::new(e)))
    }
    pub fn builtin(f: Builtin) -> Self {
        Expr::expr(ExprBody::Builtin(f))
    }
    pub fn con(name: Symbol, es: Vec<Expr>) -> Self {
        Expr::expr(ExprBody::Con(NameOccurrence::new(name), es))
    }
    pub fn if_(e1: Expr, e2: Expr, e3: Expr) -> Self {
        Expr::expr(ExprBody::If(Box::new(e1), Box::new(e2), Box::new(e3)))
    }
    pub fn match_(e: Expr, arms: Vec<MatchArm>) -> Self {
        Expr::expr(ExprBody::Match(Box::new(e), arms))
    }

    pub fn record(fields: Vec<ExprField>) -> Self {
        Expr::expr(ExprBody::Record(fields))
    }

    pub fn tuple(elems: Vec<Expr>) -> Self {
        Expr::expr(ExprBody::Tuple(elems))
    }

    pub fn array(elems: Vec<Expr>) -> Self {
        Expr::expr(ExprBody::Array(elems))
    }

    pub fn raw_trait_record(raw: RawTraitHead) -> Self {
        Expr::expr(ExprBody::RawTraitRecord(raw))
    }

    pub fn field_access<S: Into<String>>(e: Expr, s: S) -> Self {
        Expr::expr(ExprBody::FieldAccess(Box::new(e), FieldSelector { name: s.into(), span: None }))
    }

    pub fn tuple_access(e: Expr, index: usize) -> Self {
        Expr::expr(ExprBody::TupleAccess(Box::new(e), TupleSelector { index, span: None }))
    }

    pub fn index_access(e: Expr, i: Expr) -> Self {
        Expr::expr(ExprBody::IndexAccess(Box::new(e), Box::new(i)))
    }

    pub fn block(items: Vec<Item>) -> Self {
        Expr::expr(ExprBody::Block(items))
    }
}

// ----------------------------------------------
// FreeTypeVars
impl FreeVars for Expr {
    fn free_vars(&self, ctx: &mut UnifiedContext, acc: &mut IndexSet<Var>) {
        if let Some(overload) = &self.overload { overload.free_vars(ctx, acc); }
        match &self.ty {
            Some(ty) => {
                ty.free_vars(ctx, acc);
            }
            None => {}
        }
        self.body.free_vars(ctx, acc);
    }
}

impl FreeVars for ExprBody {
    fn free_vars(&self, ctx: &mut UnifiedContext, acc: &mut IndexSet<Var>) {
        match self {
            ExprBody::Lit(_) => {}
            ExprBody::Var(_) => {}
            ExprBody::App(f, x) => {
                f.free_vars(ctx, acc);
                x.free_vars(ctx, acc);
            }

            ExprBody::ProcCall(callee, args) => {
                callee.free_vars(ctx, acc);
                for arg in args {
                    arg.free_vars(ctx, acc);
                }
            }

            ExprBody::Abs(_, e) | ExprBody::Proc(_, e) => {
                e.free_vars(ctx, acc);
            }
            ExprBody::If(cond_expr, then_expr, else_expr) => {
                cond_expr.free_vars(ctx, acc);
                then_expr.free_vars(ctx, acc);
                else_expr.free_vars(ctx, acc);
            }
            ExprBody::Match(expr, arms) => {
                expr.free_vars(ctx, acc);
                for arm in arms {
                    arm.expr.free_vars(ctx, acc);
                }
            }
            ExprBody::Block(items) => {
                for item in items {
                    item.free_vars(ctx, acc);
                }
            }

            ExprBody::Builtin(_) => {}

            ExprBody::Con(_, es) => {
                for e in es {
                    e.free_vars(ctx, acc);
                }
            }

            ExprBody::Array(es) => {
                for e in es {
                    e.free_vars(ctx, acc);
                }
            }
            ExprBody::IndexAccess(base, index) => {
                base.free_vars(ctx, acc);
                index.free_vars(ctx, acc);
            }

            ExprBody::Tuple(es) => {
                for e in es {
                    e.free_vars(ctx, acc);
                }
            }
            ExprBody::TupleAccess(base, _index) => {
                base.free_vars(ctx, acc);
            }

            ExprBody::RawTraitRecord(_) => {}
            ExprBody::TraitRecord(head) => {
                head.free_vars(ctx, acc);
            }
            ExprBody::Record(fields) => {
                for field in fields {
                    field.value.free_vars(ctx, acc);
                }
            }
            ExprBody::FieldAccess(base, _field_label) => {
                base.free_vars(ctx, acc);
            }
        }
    }
}

// ----------------------------------------------
// Repr
impl Repr for Expr {
    fn repr(&self, ctx: &mut UnifiedContext) -> Self {
        let span = self.span.clone();
        let ty = match &self.ty {
            Some(ty) => Some(ty.repr(ctx)),
            None => None,
        };
        let ty_annotated = self.ty_annotated.clone();

        let Expr {body, ..} = match &self.body {
            ExprBody::Lit(_) => { self.clone() }
            ExprBody::Var(_) => { self.clone() }
            ExprBody::App(f, x) => {
                let f = f.repr(ctx);
                let x = x.repr(ctx);
                Expr::app(f, x)
            }

            ExprBody::Proc(params, body) => {
                Expr::proc(params.clone(), body.repr(ctx))
            }
            ExprBody::ProcCall(callee, args) => Expr::proc_call(
                callee.repr(ctx),
                args.iter().map(|arg| arg.repr(ctx)).collect(),
            ),
            ExprBody::Abs(pat, e) => {
                let pat = pat.clone();
                let e = e.repr(ctx);
                Expr::abs(pat, e)
            }
            ExprBody::If(cond_expr, then_expr, else_expr) => {
                let cond_expr = cond_expr.repr(ctx);
                let then_expr = then_expr.repr(ctx);
                let else_expr = else_expr.repr(ctx);
                Expr::if_(cond_expr, then_expr, else_expr)
            }
            ExprBody::Match(expr, arms) => {
                let expr = expr.repr(ctx);
                let arms = arms.iter().map(|arm| MatchArm {
                    span: arm.span,
                    pat: arm.pat.clone(),
                    expr: arm.expr.repr(ctx),
                }).collect();
                Expr::match_(expr, arms)
            }
            ExprBody::Block(items) => {
                let items = items.iter().map(|item| item.repr(ctx)).collect();
                Expr::block(items)
            }

            ExprBody::Builtin(_) => { self.clone() }
            ExprBody::Con(name, es) => {
                let es = es.iter().map(|e| e.repr(ctx)).collect();
                Expr::expr(ExprBody::Con(name.clone(), es))
            }
            ExprBody::Array(es) => {
                let es = es.iter().map(|e| e.repr(ctx)).collect();
                Expr::array(es)
            }
            ExprBody::IndexAccess(base, index) => {
                let base = base.repr(ctx);
                let index = index.repr(ctx);
                Expr::index_access(base, index)
            }
            ExprBody::Tuple(es) => {
                let es = es.iter().map(|e| e.repr(ctx)).collect();
                Expr::tuple(es)
            }
            ExprBody::TupleAccess(base, index) => {
                let base = base.repr(ctx);
                Expr::expr(ExprBody::TupleAccess(Box::new(base), index.clone()))
            }

            ExprBody::RawTraitRecord(_) => { self.clone() }
            ExprBody::TraitRecord(head) => {
                let head = head.repr(ctx);
                Expr::expr(ExprBody::TraitRecord(head))
            }
            ExprBody::Record(fields) => {
                let fields = fields.iter().map(|field| ExprField {
                    span: field.span,
                    name_span: field.name_span,
                    name: field.name.clone(),
                    value: field.value.repr(ctx),
                }).collect();
                Expr::record(fields)
            }
            ExprBody::FieldAccess(base, field_label) => {
                let base = base.repr(ctx);
                let field_label = field_label.clone();
                Expr::expr(ExprBody::FieldAccess(Box::new(base), field_label))
            }
        };
        Expr { span, body, ty, ty_annotated, overload: self.overload.as_ref().map(|s| s.repr(ctx)), purity: self.purity }
    }
}

// ----------------------------------------------
// ApplySubst
impl ApplySubst for Expr {
    fn apply_subst(&self, subst: &Subst) -> Self {
        let span = self.span.clone();
        let ty = match &self.ty {
            Some(ty) => Some(ty.apply_subst(subst)),
            None => None,
        };
        let ty_annotated = self.ty_annotated.clone();

        let Expr {body, ..} = match &self.body {
            ExprBody::Lit(_) => { self.clone() }
            ExprBody::Var(_) => { self.clone() }
            ExprBody::App(f, x) => {
                let f = f.apply_subst(subst);
                let x = x.apply_subst(subst);
                Expr::app(f, x)
            }

            ExprBody::Proc(params, body) => {
                Expr::proc(params.clone(), body.apply_subst(subst))
            }
            ExprBody::ProcCall(callee, args) => Expr::proc_call(
                callee.apply_subst(subst),
                args.iter().map(|arg| arg.apply_subst(subst)).collect(),
            ),
            ExprBody::Abs(pat, e) => {
                let pat = pat.clone();
                let e = e.apply_subst(subst);
                Expr::abs(pat, e)
            }
            ExprBody::If(cond_expr, then_expr, else_expr) => {
                let cond_expr = cond_expr.apply_subst(subst);
                let then_expr = then_expr.apply_subst(subst);
                let else_expr = else_expr.apply_subst(subst);
                Expr::if_(cond_expr, then_expr, else_expr)
            }
            ExprBody::Match(expr, arms) => {
                let expr = expr.apply_subst(subst);
                let arms = arms.iter().map(|arm| MatchArm {
                    span: arm.span,
                    pat: arm.pat.clone(),
                    expr: arm.expr.apply_subst(subst),
                }).collect();
                Expr::match_(expr, arms)
            }
            ExprBody::Block(items) => {
                let items = items.iter().map(|item| item.apply_subst(subst)).collect();
                Expr::block(items)
            }

            ExprBody::Builtin(_) => { self.clone() }
            ExprBody::Con(name, es) => {
                let es = es.iter().map(|e| e.apply_subst(subst)).collect();
                Expr::expr(ExprBody::Con(name.clone(), es))
            }
            ExprBody::Array(es) => {
                let es = es.iter().map(|e| e.apply_subst(subst)).collect();
                Expr::array(es)
            }
            ExprBody::IndexAccess(base, index) => {
                let base = base.apply_subst(subst);
                let index = index.apply_subst(subst);
                Expr::index_access(base, index)
            }
            ExprBody::Tuple(es) => {
                let es = es.iter().map(|e| e.apply_subst(subst)).collect();
                Expr::tuple(es)
            }
            ExprBody::TupleAccess(base, index) => {
                let base = base.apply_subst(subst);
                Expr::expr(ExprBody::TupleAccess(Box::new(base), index.clone()))
            }

            ExprBody::RawTraitRecord(_) => { self.clone() }
            ExprBody::TraitRecord(head) => {
                let head = head.apply_subst(subst);
                Expr::expr(ExprBody::TraitRecord(head))
            }
            ExprBody::Record(fields) => {
                let fields = fields.iter().map(|field| ExprField {
                    span: field.span,
                    name_span: field.name_span,
                    name: field.name.clone(),
                    value: field.value.apply_subst(subst),
                }).collect();
                Expr::record(fields)
            }
            ExprBody::FieldAccess(base, field_label) => {
                let base = base.apply_subst(subst);
                let field_label = field_label.clone();
                Expr::expr(ExprBody::FieldAccess(Box::new(base), field_label))
            }
        };
        Expr { span, body, ty, ty_annotated, overload: self.overload.as_ref().map(|s| s.apply_subst(subst)), purity: self.purity }
    }
}

// ----------------------------------------------
// SchemePretty

// ----------------------------------------------
// Pretty

// ----------------------------------------------
// fmt::Display
impl fmt::Display for Expr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.body {
            ExprBody::Lit(a)            => write!(f, "{}", a),
            // ExprBody::Var(x)            => write!(f, "{}", x),
            ExprBody::Var(x)            => write!(f, "{}", x.value.pretty()),
            ExprBody::Abs(x, e)         => write!(f, "λ{}.{}", x, e),
            ExprBody::App(e1, e2) => {
                match e2.body {
                    ExprBody::Abs(_, _) | ExprBody::App(_, _) => {
                        write!(f, "{} ({})", e1, e2)
                    }
                    _ => {
                        write!(f, "{} {}", e1, e2)
                    }
                }
            }
            ExprBody::Proc(params, body) => {
                let params: Vec<_> = params.iter().map(ToString::to_string).collect();
                write!(f, "proc({}) {}", params.join(", "), body)
            }
            ExprBody::ProcCall(callee, args) => {
                let args: Vec<_> = args.iter().map(ToString::to_string).collect();
                if let ExprBody::Var(NameOccurrence { value: Symbol::Unresolved(path), .. }) = &callee.body {
                    write!(f, "{}({})", path.pretty(), args.join(", "))
                } else {
                    write!(f, "{}({})", callee, args.join(", "))
                }
            }
            ExprBody::If(e1, e2, e3)    => write!(f, "if ({}) {} else {}", e1, e2, e3),
            ExprBody::Match(expr, arms) => {
                let s: Vec<String>
                    = arms.iter()
                          .map(|arm| format!("  {} => {},", arm.pat, arm.expr))
                          .collect();
                write!(f, "match ({}) {{\n{}\n}}", *expr, s.join("\n"))
            }
            ExprBody::Builtin(b) => write!(f, "{:?}", b),
            ExprBody::Con(name, args) => {
                if args.is_empty() {
                    write!(f, "{}", name.value)
                }
                else {
                    // 引数が複雑なら括弧を付ける
                    let inner: Vec<String> = args.iter().map(|v| {
                        match v.body {
                            ExprBody::Lit(_) | ExprBody::Tuple(_) | ExprBody::Record(_)  => v.to_string(),
                            ExprBody::Con(_, ref a) if a.is_empty() => v.to_string(),
                            _ => format!("({})", v),
                        }
                    }).collect();
                    write!(f, "{} {}", name.value, inner.join(" "))
                }
            }
            ExprBody::Tuple(es) => {
                assert!(!es.is_empty());
                if es.len() == 1 {
                    write!(f, "({},)", es[0])
                }
                else {
                    let s: Vec<String> = es.iter().map(|t| t.to_string()).collect();
                    write!(f, "({})", s.join(", "))
                }
            }
            ExprBody::Array(es) => {
                let s: Vec<String> = es.iter().map(|t| t.to_string()).collect();
                write!(f, "@[{}]", s.join(", "))
            }
            ExprBody::Record(fields) => {
                if fields.is_empty() {
                    write!(f, "@{{}}")
                }
                else {
                    let s: Vec<String>
                        = fields.iter()
                                .map(|field| format!("{} = {}", field.name, field.value))
                                .collect();
                    write!(f, "@{{ {} }}", s.join(", "))
                }
            }
            ExprBody::RawTraitRecord(raw_constraint) => {
                write!(f, "@{{ {:?} }}", raw_constraint)
            }
            ExprBody::TraitRecord(head) => {
                write!(f, "@{{{}}}", head.pretty())
            }
            ExprBody::FieldAccess(base, field) => {
                match base.body {
                    ExprBody::Abs(_,_) | ExprBody::App(_,_) | ExprBody::If(_,_,_) => {
                        write!(f, "({}).{}", base, Symbol::local(&field.name).pretty())
                    }
                    _ => write!(f, "{}.{}", base, Symbol::local(&field.name).pretty())
                }
            }
            ExprBody::TupleAccess(base, index) => {
                match base.body {
                    ExprBody::Abs(_,_) | ExprBody::App(_,_) | ExprBody::If(_,_,_) => {
                        write!(f, "({}).{}", base, index.index)
                    }
                    _ => write!(f, "{}.{}", base, index.index)
                }
            }
            ExprBody::IndexAccess(base, index) => {
                match base.body {
                    ExprBody::Abs(_,_) | ExprBody::App(_,_) | ExprBody::If(_,_,_) => {
                        write!(f, "({})[{}]", base, index)
                    }
                    _ => write!(f, "{}[{}]", base, index)
                }
            }
            ExprBody::Block(items) => {
                let s: Vec<_> = items.iter().map(|e| format!("  {}", e)).collect();
                write!(f, "{{\n{}\n}}", s.join(";\n"))
            }
        }
    }
}

// ----------------------------------------------
// SchemePretty
impl RenameForPretty for Expr {
    fn rename_var(&self, map: &mut VarNameMap) -> Self {
        let span = self.span.clone();
        let ty = match &self.ty {
            Some(ty) => Some(ty.rename_var(map)),
            None => None,
        };
        let ty_annotated = self.ty_annotated.clone();

        let Expr {body, ..} = match &self.body {
            ExprBody::Lit(_) => { self.clone() }
            ExprBody::Var(_) => { self.clone() }
            ExprBody::App(f, x) => {
                let f = f.rename_var(map);
                let x = x.rename_var(map);
                Expr::app(f, x)
            }

            ExprBody::Proc(params, body) => {
                Expr::proc(params.clone(), body.rename_var(map))
            }
            ExprBody::ProcCall(callee, args) => Expr::proc_call(
                callee.rename_var(map),
                args.iter().map(|arg| arg.rename_var(map)).collect(),
            ),
            ExprBody::Abs(pat, e) => {
                let pat = pat.clone();
                let e = e.rename_var(map);
                Expr::abs(pat, e)
            }
            ExprBody::If(cond_expr, then_expr, else_expr) => {
                let cond_expr = cond_expr.rename_var(map);
                let then_expr = then_expr.rename_var(map);
                let else_expr = else_expr.rename_var(map);
                Expr::if_(cond_expr, then_expr, else_expr)
            }
            ExprBody::Match(expr, arms) => {
                let expr = expr.rename_var(map);
                let arms = arms.iter().map(|arm| MatchArm {
                    span: arm.span,
                    pat: arm.pat.clone(),
                    expr: arm.expr.rename_var(map),
                }).collect();
                Expr::match_(expr, arms)
            }
            ExprBody::Block(items) => {
                let items = items.iter().map(|item| item.rename_var(map)).collect();
                Expr::block(items)
            }

            ExprBody::Builtin(_) => { self.clone() }
            ExprBody::Con(name, es) => {
                let es = es.iter().map(|e| e.rename_var(map)).collect();
                Expr::expr(ExprBody::Con(name.clone(), es))
            }
            ExprBody::Array(es) => {
                let es = es.iter().map(|e| e.rename_var(map)).collect();
                Expr::array(es)
            }
            ExprBody::IndexAccess(base, index) => {
                let base = base.rename_var(map);
                let index = index.rename_var(map);
                Expr::index_access(base, index)
            }
            ExprBody::Tuple(es) => {
                let es = es.iter().map(|e| e.rename_var(map)).collect();
                Expr::tuple(es)
            }
            ExprBody::TupleAccess(base, index) => {
                let base = base.rename_var(map);
                Expr::expr(ExprBody::TupleAccess(Box::new(base), index.clone()))
            }

            ExprBody::RawTraitRecord(_) => { self.clone() }
            ExprBody::TraitRecord(head) => {
                let head = head.rename_var(map);
                Expr::expr(ExprBody::TraitRecord(head))
            }
            ExprBody::Record(fields) => {
                let fields = fields.iter().map(|field| ExprField {
                    span: field.span,
                    name_span: field.name_span,
                    name: field.name.clone(),
                    value: field.value.rename_var(map),
                }).collect();
                Expr::record(fields)
            }
            ExprBody::FieldAccess(base, field_label) => {
                let base = base.rename_var(map);
                let field_label = field_label.clone();
                Expr::expr(ExprBody::FieldAccess(Box::new(base), field_label))
            }
        };
        Expr { span, body, ty, ty_annotated, overload: self.overload.as_ref().map(|s| s.rename_var(map)), purity: self.purity }
    }
}
