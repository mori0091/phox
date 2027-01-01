//! Traverse the positions carried by shared syntax and compiler errors.
use crate::{error::Error, module::*, source::{SourceMap, SourceSpan}, syntax::ast::*};

pub(crate) struct Positions<F>(pub F);

pub(crate) fn validate(
    sources: &SourceMap,
) -> Positions<impl FnMut(SourceSpan) -> Result<(), SourceSpan> + '_> {
    Positions(|span| sources.slice(span).map(|_| ()).ok_or(span))
}

impl<F: FnMut(SourceSpan) -> Result<(), SourceSpan>> Positions<F> {
    fn one(&mut self, span: Option<SourceSpan>) -> Result<(), SourceSpan> {
        span.map_or(Ok(()), &mut self.0)
    }

    fn pair(&mut self, a: Option<SourceSpan>, b: Option<SourceSpan>) -> Result<(), SourceSpan> {
        self.one(a)?;
        self.one(b)
    }

    fn name<T>(
        &mut self,
        NameOccurrence { value: _, span }: &NameOccurrence<T>,
    ) -> Result<(), SourceSpan> {
        self.one(*span)
    }

    pub fn items(&mut self, items: &[Item]) -> Result<(), SourceSpan> {
        items.iter().try_for_each(|item| {
            let Item {
                span,
                body,
                constraints: _,
            } = item;
            self.one(*span)?;
            match body {
                ItemBody::Decl(decl) => self.decl(decl),
                ItemBody::Stmt(Stmt::Let(pat, expr) | Stmt::LetRec(pat, expr)) => {
                    self.pat(pat)?;
                    self.expr(expr)
                }
                ItemBody::Expr(expr) => self.expr(expr),
            }
        })
    }

    pub(crate) fn decl(&mut self, decl: &Decl) -> Result<(), SourceSpan> {
        match decl {
            Decl::Mod(ModuleDecl {
                name: _,
                name_span,
                body_span,
                items,
            }) => {
                self.pair(*name_span, *body_span)?;
                items.as_deref().map_or(Ok(()), |items| self.items(items))
            }
            Decl::Use(PathGlob::Absolute(root) | PathGlob::Relative(root)) => self.glob(root),
            Decl::RawType(RawTypeDef {
                name: _,
                name_span,
                params,
                variants,
            }) => {
                self.one(*name_span)?;
                self.raw_params(params)?;
                variants.iter().try_for_each(
                    |RawVariant {
                         span,
                         name_span,
                         body,
                     }| {
                        self.pair(*span, *name_span)?;
                        match body {
                            RawVariantBody::Unit(_) => Ok(()),
                            RawVariantBody::Tuple(_, args) => self.types(args),
                        }
                    },
                )
            }
            Decl::NamedType(TypeDef {
                name: _,
                name_span,
                params,
                variants,
            }) => {
                self.one(*name_span)?;
                params
                    .iter()
                    .try_for_each(|TypeParam { id: _, span }| self.one(*span))?;
                variants.iter().try_for_each(
                    |Variant {
                         span,
                         name_span,
                         body,
                     }| {
                        self.pair(*span, *name_span)?;
                        match body {
                            VariantBody::Unit(_) => Ok(()),
                            VariantBody::Tuple(_, args) => args
                                .iter()
                                .try_for_each(|VariantArg { ty: _, span }| self.one(*span)),
                        }
                    },
                )
            }
            Decl::Trait(RawTrait {
                name: _,
                name_span,
                params,
                members,
            }) => {
                self.one(*name_span)?;
                self.raw_params(params)?;
                members.iter().try_for_each(
                    |RawTraitMember {
                         span,
                         name_span,
                         name: _,
                         ty,
                     }| {
                        self.pair(*span, *name_span)?;
                        self.ty(ty)
                    },
                )
            }
            Decl::RawImpl(RawImpl { head, members }) => {
                self.raw_head(head)?;
                members.iter().try_for_each(
                    |RawImplMember {
                         span,
                         name_span,
                         name: _,
                         expr,
                     }| {
                        self.pair(*span, *name_span)?;
                        self.expr(expr)
                    },
                )
            }
            Decl::NamedImpl(NamedImpl { head, members }) => {
                self.head(head)?;
                members.iter().try_for_each(
                    |NamedImplMember {
                         span,
                         name_span,
                         name: _,
                         expr,
                     }| {
                        self.pair(*span, *name_span)?;
                        self.expr(expr)
                    },
                )
            }
            Decl::SchImpl(scheme) => self.typed_impl(&scheme.target),
            Decl::RawStarlet(RawStarlet {
                name: _,
                name_span,
                expr,
            }) => {
                self.one(*name_span)?;
                self.expr(expr)
            }
            Decl::NamedStarlet(NamedStarlet {
                name: _,
                name_span,
                expr,
            }) => {
                self.one(*name_span)?;
                self.expr(expr)
            }
            Decl::SchStarlet(scheme) => self.typed_starlet(&scheme.target),
        }
    }

    pub fn typed_impl(
        &mut self,
        TypedImpl { head, members }: &TypedImpl,
    ) -> Result<(), SourceSpan> {
        self.head(head)?;
        members.iter().try_for_each(
            |TypedImplMember {
                 span,
                 name_span,
                 name: _,
                 expr,
                 ty: _,
             }| {
                self.pair(*span, *name_span)?;
                self.expr(expr)
            },
        )
    }

    pub fn typed_starlet(
        &mut self,
        TypedStarlet {
            name: _,
            name_span,
            expr,
            ty: _,
        }: &TypedStarlet,
    ) -> Result<(), SourceSpan> {
        self.one(*name_span)?;
        self.expr(expr)
    }

    fn glob(&mut self, PathGlobNode { span, body }: &PathGlobNode) -> Result<(), SourceSpan> {
        self.one(*span)?;
        match body {
            PathGlobNodeBody::Tree(_, children) => {
                children.iter().try_for_each(|child| self.glob(child))
            }
            PathGlobNodeBody::List(_, PathGlobLeaf::Wildcard { span }) => self.one(*span),
            PathGlobNodeBody::List(
                _,
                PathGlobLeaf::Elem {
                    name: _,
                    name_span,
                    alias,
                },
            ) => {
                self.one(*name_span)?;
                if let Some(ImportAlias { name: _, name_span }) = alias {
                    self.one(*name_span)?;
                }
                Ok(())
            }
        }
    }

    fn raw_params(&mut self, params: &[RawTypeParam]) -> Result<(), SourceSpan> {
        params
            .iter()
            .try_for_each(|RawTypeParam { name: _, span }| self.one(*span))
    }

    fn raw_head(
        &mut self,
        RawTraitHead {
            span,
            name_span,
            name: _,
            params,
        }: &RawTraitHead,
    ) -> Result<(), SourceSpan> {
        self.pair(*span, *name_span)?;
        self.types(params)
    }

    fn head(
        &mut self,
        ResolvedTraitHead {
            span,
            name_span,
            head: _,
            arg_spans,
        }: &ResolvedTraitHead,
    ) -> Result<(), SourceSpan> {
        self.pair(*span, *name_span)?;
        arg_spans.iter().try_for_each(|span| self.one(*span))
    }

    fn types(&mut self, types: &[RawType]) -> Result<(), SourceSpan> {
        types.iter().try_for_each(|ty| self.ty(ty))
    }

    fn ty(&mut self, RawType { span, body }: &RawType) -> Result<(), SourceSpan> {
        self.one(*span)?;
        match body {
            RawTypeBody::VarName(name) => self.name(name),
            RawTypeBody::ConName(name) => self.name(name),
            RawTypeBody::App(a, b) | RawTypeBody::Fun(a, b) => {
                self.ty(a)?;
                self.ty(b)
            }
            RawTypeBody::Proc(args, result) => {
                self.types(args)?;
                self.ty(result)
            }
            RawTypeBody::Array(ty) => self.ty(ty),
            RawTypeBody::Tuple(types) => self.types(types),
            RawTypeBody::Record(fields) => fields.iter().try_for_each(
                |RawTypeField {
                     span,
                     name_span,
                     name: _,
                     ty,
                 }| {
                    self.pair(*span, *name_span)?;
                    self.ty(ty)
                },
            ),
        }
    }

    fn pats(&mut self, pats: &[Pat]) -> Result<(), SourceSpan> {
        pats.iter().try_for_each(|pat| self.pat(pat))
    }

    fn pat(&mut self, Pat { span, body }: &Pat) -> Result<(), SourceSpan> {
        self.one(*span)?;
        match body {
            PatBody::Wildcard | PatBody::Lit(_) => Ok(()),
            PatBody::Var(name) => self.name(name),
            PatBody::Con(name, args) => {
                self.name(name)?;
                self.pats(args)
            }
            PatBody::Tuple(args) => self.pats(args),
            PatBody::Record(fields) => fields.iter().try_for_each(
                |PatField {
                     span,
                     name_span,
                     name: _,
                     pat,
                 }| {
                    self.pair(*span, *name_span)?;
                    self.pat(pat)
                },
            ),
            PatBody::Array(args, rest) => {
                self.pats(args)?;
                if let Some(PatRest { span, body }) = rest {
                    self.one(*span)?;
                    match body {
                        PatRestBody::Named(name) => self.name(name)?,
                        PatRestBody::Any => {}
                    }
                }
                Ok(())
            }
        }
    }

    fn exprs(&mut self, exprs: &[Expr]) -> Result<(), SourceSpan> {
        exprs.iter().try_for_each(|expr| self.expr(expr))
    }

    pub fn expr(
        &mut self,
        Expr {
            span,
            body,
            ty: _,
            ty_annotated,
            overload: _,
            purity: _,
        }: &Expr,
    ) -> Result<(), SourceSpan> {
        self.one(*span)?;
        if let Some(TypeAnnotation { span, body }) = ty_annotated {
            self.one(*span)?;
            match body {
                TypeAnnotationBody::Raw(ty) => self.ty(ty)?,
                TypeAnnotationBody::Named(_) => {}
            }
        }
        self.expr_body(body)
    }

    pub(crate) fn expr_body(&mut self, body: &ExprBody) -> Result<(), SourceSpan> {
        match body {
            ExprBody::Lit(_) | ExprBody::Builtin(_) => Ok(()),
            ExprBody::Var(name) => self.name(name),
            ExprBody::Con(name, args) => {
                self.name(name)?;
                self.exprs(args)
            }
            ExprBody::Abs(pat, expr) => {
                self.pat(pat)?;
                self.expr(expr)
            }
            ExprBody::Array(args) | ExprBody::Tuple(args) => self.exprs(args),
            ExprBody::RawTraitRecord(head) => self.raw_head(head),
            ExprBody::TraitRecord(head) => self.head(head),
            ExprBody::Record(fields) => fields.iter().try_for_each(
                |ExprField {
                     span,
                     name_span,
                     name: _,
                     value,
                 }| {
                    self.pair(*span, *name_span)?;
                    self.expr(value)
                },
            ),
            ExprBody::App(a, b) | ExprBody::IndexAccess(a, b) => {
                self.expr(a)?;
                self.expr(b)
            }
            ExprBody::Proc(params, body) => {
                self.pats(params)?;
                self.expr(body)
            }
            ExprBody::ProcCall(callee, args) => {
                self.expr(callee)?;
                self.exprs(args)
            }
            ExprBody::If(a, b, c) => {
                self.expr(a)?;
                self.expr(b)?;
                self.expr(c)
            }
            ExprBody::Match(scrutinee, arms) => {
                self.expr(scrutinee)?;
                arms.iter().try_for_each(|MatchArm { span, pat, expr }| {
                    self.one(*span)?;
                    self.pat(pat)?;
                    self.expr(expr)
                })
            }
            ExprBody::Block(items) => self.items(items),
            ExprBody::TupleAccess(expr, TupleSelector { index: _, span })
            | ExprBody::FieldAccess(expr, FieldSelector { name: _, span }) => {
                self.one(*span)?;
                self.expr(expr)
            }
        }
    }

    pub fn error(&mut self, error: &Error) -> Result<(), SourceSpan> {
        match error {
            Error::NoMatchingOverload(expr) => self.expr(expr),
            Error::UnsupportedLetRecPattern(pat) => self.pat(pat),
            Error::ConflictStarlet { it } => self.typed_starlet(&it.target),
            Error::InvalidSourceSpan(_)
            | Error::Message(_)
            | Error::InvalidAst(_)
            | Error::UnknownPath(_)
            | Error::ModuleDependencyCycle(_)
            | Error::UnknownTrait(_)
            | Error::UnknownTraitMember(_)
            | Error::UnusedTraitParameters { .. }
            | Error::InvalidImpl { .. }
            | Error::ConflictAlias { .. }
            | Error::TraitArityMismatch { .. }
            | Error::UnificationFail { .. }
            | Error::TypeMismatch(..)
            | Error::UntrackedOverloadSelection(_)
            | Error::RecursiveType
            | Error::UnboundVariable(_)
            | Error::AmbiguousVariable { .. }
            | Error::ConflictImpl { .. }
            | Error::OverlappingImpl { .. }
            | Error::MissingType(_)
            | Error::MissingImpl(_)
            | Error::AmbiguousImpl { .. }
            | Error::UnknownConstructor(_)
            | Error::ConstructorArityMismatch(..)
            | Error::EmptyMatch
            | Error::DuplicatePatternBinding(_)
            | Error::ExpectedArray(_)
            | Error::ExpectedTuple(_)
            | Error::TupleLengthMismatch(..)
            | Error::IndexOutOfBounds(..)
            | Error::ExpectedRecord(_)
            | Error::UnknownField(..)
            | Error::DivisionByZero => Ok(()),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::*;
    use super::*;
    use crate::source::SourceOrigin;

    #[test]
    fn deep_positions_survive_resolution_inference_and_type_transforms() {
        use crate::reference_resolution::resolve_expression;
        use crate::source::Span;
        use crate::typesys::{
            generalize, ApplySubst, InferCtx, RenameForPretty, Repr, Subst, Type, Var, VarNameMap,
        };

        let mut engine = test_engine();
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        engine.run("type PositionBox a = PositionBox a;").unwrap();
        let source = r"/* é */ \value. match (value) {
            PositionBox @{ data = @[head, tail..] } => (@{ result = (head) }.result, tail)
        }";
        let id = engine.register_source(SourceOrigin::Api, source.into()).unwrap();
        let other_id = engine.register_source(SourceOrigin::Api, source.into()).unwrap();
        assert_ne!(id, other_id);
        let mut parsed = parse_expr(engine.source_map(), id).unwrap();
        let empty_span = engine.source_map().span(other_id, Span::new(0, 0).unwrap());
        parsed.span = empty_span;
        assert!(parsed.span.is_some());
        let positions = |expr: &Expr| {
            let mut spans = Vec::new();
            Positions(|span| {
                spans.push(span);
                Ok(())
            }).expr(expr).unwrap();
            spans
        };
        let expected = positions(&parsed);
        let check = |expr: &Expr, engine: &PhoxEngine| {
            assert_eq!(positions(expr), expected);
            assert_eq!(engine.source_map().slice(expr.span.unwrap()), Some(""));
        };
        for snippet in ["PositionBox", "data", "head", "tail..", "result", "(head)"] {
            assert!(expected.iter().any(|span| span.source() == id
                && engine.source_map().slice(*span) == Some(snippet)), "{snippet}");
        }
        let standalone = resolve_expression(
            engine.declaration_index(),
            engine.import_index(),
            &root.borrow().path(),
            &parsed,
        ).unwrap();
        assert_ne!(standalone.body, parsed.body);
        check(&standalone, &engine);

        let mut items = vec![Item::expr(parsed)];
        engine.run_items(&root, &mut items).unwrap();
        let ItemBody::Expr(compiled) = &items[0].body else { panic!("expected expression") };
        check(compiled, &engine);
        let scheme = generalize(&mut engine.ctx, &InferCtx::new(), compiled);
        check(&scheme.target, &engine);
        let (_, instantiated) = scheme.instantiate(&mut engine.ctx);
        assert_ne!(instantiated.ty, scheme.target.ty);
        check(&instantiated, &engine);

        let [Var::Ty(var)] = scheme.vars.as_slice() else { panic!("expected one type parameter") };
        let substituted = scheme.target.apply_subst(&Subst::from([(Var::Ty(*var), Type::int())]));
        assert_ne!(substituted.ty, scheme.target.ty);
        check(&substituted, &engine);
        let renamed = scheme.target.rename_var(&mut VarNameMap::new());
        assert_ne!(renamed.ty, scheme.target.ty);
        check(&renamed, &engine);

        engine.ctx.ty.unify(&Type::Var(*var), &Type::int()).unwrap();
        let normalized = scheme.target.repr(&mut engine.ctx);
        assert_eq!(normalized.ty, substituted.ty);
        check(&normalized, &engine);
    }

    #[test]
    fn procedure_resolution_and_host_wrappers_preserve_written_positions() {
        use crate::reference_resolution::resolve_expression;

        let mut engine = test_engine();
        engine.run("*let position_call! = proc(x) { x };").unwrap();
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let text = "/* é */ position_call!(42)";
        let id = engine.register_source(SourceOrigin::Api, text.into()).unwrap();
        let parsed = parse_expr(engine.source_map(), id).unwrap();
        let resolved = resolve_expression(
            engine.declaration_index(),
            engine.import_index(),
            &root.borrow().path(),
            &parsed,
        ).unwrap();
        let (ExprBody::ProcCall(raw_callee, raw_args), ExprBody::ProcCall(callee, args)) =
            (&parsed.body, &resolved.body) else { panic!("expected procedure calls") };
        let (ExprBody::Var(raw_name), ExprBody::Var(name)) =
            (&raw_callee.body, &callee.body) else { panic!("expected callee names") };
        assert_ne!(name.value, raw_name.value);
        assert_eq!(name.span, raw_name.span);
        assert_eq!(callee.span, raw_callee.span);
        assert_eq!(resolved.span, parsed.span);
        assert_eq!(args, raw_args);
        assert_eq!(engine.source_map().slice(name.span.unwrap()), Some("position_call!"));

        let entry = validation::prepare_host_entry(parsed.clone()).unwrap();
        let ItemBody::Expr(call) = entry.body else { panic!("expected host call") };
        let ExprBody::ProcCall(callee, args) = &call.body else { panic!("expected wrapper call") };
        let ExprBody::Proc(params, block) = &callee.body else { panic!("expected wrapper procedure") };
        let ExprBody::Block(items) = &block.body else { panic!("expected wrapper block") };
        assert!(args.is_empty() && params.is_empty());
        assert_eq!((entry.span, call.span, callee.span, block.span), (None, None, None, None));
        let ItemBody::Expr(written) = &items[0].body else { panic!("expected original call") };
        let ExprBody::ProcCall(written_callee, written_args) = &written.body else {
            panic!("expected original call");
        };
        assert_eq!(written.span, parsed.span);
        assert_eq!(written_callee, raw_callee);
        assert_eq!(written_args[0].span, raw_args[0].span);
        assert_eq!(written_args[0].body, raw_args[0].body);
        assert_eq!(written.purity, Some(Purity::Impure));
        assert_eq!(written_args[0].purity, Some(Purity::Pure));
        let value = engine.finish_submission(&root, Submission::Host(parsed), SubmissionSources::default()).unwrap().0;
        assert_eq!(value.to_string(), "42");
    }

    #[test]
    fn deep_foreign_and_deleted_positions_are_rejected_before_publication() {
        let mut engine = test_engine();
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let source = "mod nested { use ::core::Int as Number; }; 0";
        let mut items = parse_test::parse_in(&mut engine, source).unwrap();
        let valid = items.clone();
        let mut foreign = SourceMap::default();
        let foreign_id = foreign.register(SourceOrigin::Api, source.into()).unwrap();
        let foreign_span = foreign
            .span(foreign_id, crate::source::Span::new(0, 0).unwrap())
            .unwrap();
        let ItemBody::Decl(Decl::Mod(module)) = &mut items[0].body else {
            panic!("expected module");
        };
        let ItemBody::Decl(Decl::Use(PathGlob::Absolute(node))) =
            &mut module.items.as_mut().unwrap()[0].body
        else {
            panic!("expected import")
        };
        let PathGlobNodeBody::List(
            _,
            PathGlobLeaf::Elem {
                alias: Some(alias), ..
            },
        ) = &mut node.body
        else {
            panic!("expected import alias");
        };
        alias.name_span = Some(foreign_span);
        let input = items.clone();
        let error = engine.run_items(&root, &mut items).unwrap_err();
        assert_eq!(
            error.kind(),
            &SubmissionErrorKind::InvalidSourceSpan(foreign_span)
        );
        assert_eq!(items, input);
        assert!(root.get_submod("nested").is_none());

        let mut items = valid;
        let deleted = items[0].span.unwrap().source();
        engine.sources.remove(deleted).unwrap();
        let error = engine.run_items(&root, &mut items).unwrap_err();
        assert_eq!(
            error.kind(),
            &SubmissionErrorKind::InvalidSourceSpan(items[0].span.unwrap())
        );
        assert!(root.get_submod("nested").is_none());
        engine
            .run_items(&root, &mut vec![Item::expr(Expr::int(1))])
            .unwrap();
    }

    #[test]
    fn compile_error_shares_existing_source_for_a_conflicting_template() {
        let mut engine = test_engine();
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let text = r"*let shared_position = \x. x; 0";
        engine.run(text).unwrap();
        let id = engine
            .sources
            .entries()
            .find(|(_, s)| s.text() == text)
            .unwrap()
            .0;
        let mut items = parse(engine.source_map(), id).unwrap();
        let original = items.clone();
        let error = engine.run_items(&root, &mut items).unwrap_err();
        assert_eq!(items, original);
        let SubmissionErrorKind::Compile(Error::ConflictStarlet { it }) = error.kind() else {
            panic!("unexpected error: {error:?}");
        };
        let expected = it.target.name_span.unwrap();
        assert_eq!(expected.source(), id);
        assert_eq!(error.source_map().entries().count(), 1);
        let original_source = engine.source_map().get(id).unwrap().text();
        let shared_source = error.source_map().get(id).unwrap().text();
        assert!(std::ptr::eq(original_source, shared_source));
        engine.run("shared_position 5").unwrap();
        drop(engine);
        assert_eq!(error.source_map().slice(expected), Some("shared_position"));
    }

    #[cfg(feature = "test-fixtures")]
    #[test]
    fn fixture_templates_keep_resolvable_positions_in_each_engine() {
        let engine = PhoxEngine::with_boot_fixture();
        let mut other = PhoxEngine::with_boot_fixture();
        let mut count = 0;
        let mut scan = Positions(|span| {
            count += 1;
            assert_eq!(
                engine.source_map().slice(span),
                other.source_map().slice(span)
            );
            other.source_map().slice(span).map(|_| ()).ok_or(span)
        });
        for template in engine.starlet_env.iter() {
            scan.typed_starlet(&template.scheme_ref().target).unwrap();
        }
        for template in engine.impl_env.iter() {
            scan.typed_impl(&template.scheme_ref().target).unwrap();
        }
        assert!(count > 0);
        let id = engine
            .sources
            .entries()
            .find(|(_, source)| source.text().contains("use ::std::*;"))
            .unwrap()
            .0;
        let expr_span = engine
            .source_map()
            .span(id, crate::source::Span::new(0, 0).unwrap())
            .unwrap();
        let mut expr = Expr::int(22);
        expr.span = Some(expr_span);
        let root = other.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        assert_eq!(
            other
                .run_items(&root, &mut vec![Item::expr(expr)])
                .unwrap()
                .0
                .to_string(),
            "22"
        );
    }
}
