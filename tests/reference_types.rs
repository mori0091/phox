
use phox::module::{Path, Symbol};
use phox::reference_resolution::{ResolutionError, TypeParameters, TypeResolver};
use phox::syntax::ast::{
    Decl, Expr, ExprBody, ItemBody, NameOccurrence, RawStarlet, RawTrait, RawTraitHead, RawTraitMember, RawType, RawTypeBody,
    RawTypeDef, RawTypeField, RawTypeParam, RawVariant, RawVariantBody, TypeAnnotation, TypeAnnotationBody, VariantBody,
};
use phox::typesys::{Type, TypeContext, TypeExpr};

fn assert_type_span(source: &str, ty: &RawType, start: usize, text: &str) {
    assert_eq!(test_support::offsets(ty.span), (start, start + text.len()));
    assert_eq!(&source[ty.span.unwrap().range().start()..ty.span.unwrap().range().end()], text);
}

#[test]
fn adt_spans_survive_both_resolution_paths() {
    use phox::api::DEFAULT_USER_ROOT_MODULE_NAME;
    use phox::reference_resolution::ResolvedItemBody;

    let source = "/* é */ type Choice a b = Empty /* after */ | Both a /* inner */ b /* tail */; type Arr a = @[a]; type Pair a = (a, a); type Row a = @{value: a}; match (Both 1 true) { Both x _ => x, Empty => 0 }";
    let mut engine = test_support::engine();
    let parsed = test_support::parse_in(&mut engine, source).unwrap();
    let raw = |index: usize| {
        let ItemBody::Decl(Decl::RawType(def)) = &parsed[index].body else {
            panic!("expected raw type declaration");
        };
        def
    };
    let check = |span: Option<phox::source::SourceSpan>, start: usize, text: &str| {
        let span = test_support::offsets(span);
        assert_eq!(span, (start, start + text.len()));
        assert_eq!(&source[span.0..span.1], text);
    };
    let choice = raw(0);
    check(choice.name_span, 14, "Choice");
    assert_eq!(choice.params.len(), 2);
    check(choice.params[0].span, 21, "a");
    check(choice.params[1].span, 23, "b");
    let [empty, both] = choice.variants.as_slice() else { panic!("expected two variants") };
    check(empty.span, 27, "Empty");
    assert_eq!(empty.span, empty.name_span);
    check(both.span, 47, "Both a /* inner */ b");
    check(both.name_span, 47, "Both");
    let RawVariantBody::Tuple(_, args) = &both.body else { panic!("expected constructor args") };
    assert_eq!(args.len(), 2);
    check(args[0].span, 52, "a");
    check(args[1].span, 66, "b");

    for (index, name_start, name, rhs_start, rhs) in [
        (1, 85, "Arr", 93, "@[a]"),
        (2, 104, "Pair", 113, "(a, a)"),
        (3, 126, "Row", 134, "@{value: a}"),
    ] {
        let def = raw(index);
        check(def.name_span, name_start, name);
        let [variant] = def.variants.as_slice() else { panic!("expected one synthesized variant") };
        assert_eq!(variant.span, None);
        assert_eq!(variant.name_span, None);
        let RawVariantBody::Tuple(ctor, args) = &variant.body else { panic!("expected constructor") };
        assert_eq!(ctor, name);
        assert_eq!(args.len(), 1);
        check(args[0].span, rhs_start, rhs);
    }

    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut compiled = parsed.clone();
    let (value, _) = engine.run_items(&root, &mut compiled).unwrap();
    assert_eq!(value.to_string(), "1");
    let path = Path::absolute(vec![DEFAULT_USER_ROOT_MODULE_NAME]);
    let mut types = TypeContext::new();
    let mut resolver = TypeResolver::new(engine.declaration_index(), engine.import_index(), &path, &mut types);
    let resolved = resolver.resolve_module_tree(&parsed, &Default::default()).unwrap();
    for index in 0..4 {
        assert_eq!(compiled[index].span, parsed[index].span);
        assert_eq!(resolved[index].span, parsed[index].span);
        let ItemBody::Decl(Decl::NamedType(compiled)) = &compiled[index].body else {
            panic!("expected compiled type");
        };
        let ResolvedItemBody::Type(resolved) = &resolved[index].body else {
            panic!("expected resolved type");
        };
        let raw = raw(index);
        for def in [compiled, resolved] {
            assert_eq!(def.name_span, raw.name_span);
            assert_eq!(def.params.len(), raw.params.len());
            for (actual, original) in def.params.iter().zip(&raw.params) {
                assert_eq!(actual.span, original.span);
            }
            assert_eq!(def.variants.len(), raw.variants.len());
            for (actual, original) in def.variants.iter().zip(&raw.variants) {
                assert_eq!(actual.span, original.span);
                assert_eq!(actual.name_span, original.name_span);
                match (&actual.body, &original.body) {
                    (VariantBody::Unit(_), RawVariantBody::Unit(_)) => assert_eq!(actual.arity(), 0),
                    (VariantBody::Tuple(_, args), RawVariantBody::Tuple(_, originals)) => {
                        assert_eq!(args.len(), originals.len());
                        for (arg, original) in args.iter().zip(originals) {
                            assert_eq!(arg.span, original.span);
                        }
                    }
                    _ => panic!("variant shape changed"),
                }
            }
        }
    }
}

#[test]
fn adt_variant_spans_are_syntax_metadata() {
    let source = "type Flag = On /* trailing */;";
    let items = test_support::parse_items(source).unwrap();
    let ItemBody::Decl(Decl::RawType(raw)) = &items[0].body else { panic!("expected type") };
    let variant = &raw.variants[0];
    assert_eq!(test_support::offsets(variant.span), (12, 14));
    assert_eq!(variant.name_span, variant.span);
    assert_eq!(&source[variant.span.unwrap().range().start()..variant.span.unwrap().range().end()], "On");
    assert_eq!(test_support::offsets(items[0].span), (0, 14));
    let unlocated = RawVariant::new(variant.body.clone());
    assert_eq!((unlocated.span, unlocated.name_span), (None, None));
    assert_ne!(variant, &unlocated);
    assert_eq!(format!("{variant:?}"), format!("{unlocated:?}"));

    let declarations = Default::default();
    let imports = Default::default();
    let path = Path::absolute(vec!["test"]);
    let mut types = TypeContext::new();
    let mut resolver = TypeResolver::new(&declarations, &imports, &path, &mut types);
    let resolved = resolver.resolve_type_definition(raw).unwrap();
    let original = &resolved.variants[0];
    let mut relocated = original.clone();
    relocated.span = None;
    relocated.name_span = None;
    assert_ne!(&relocated, original);
    assert_eq!(
        relocated.as_scheme(&resolved.name, &[]),
        original.as_scheme(&resolved.name, &[])
    );
    assert_eq!(format!("{relocated:?}"), format!("{original:?}"));

    let items = test_support::parse_items("type Choice a b = Both b a;").unwrap();
    let ItemBody::Decl(Decl::RawType(raw)) = &items[0].body else { panic!("expected type") };
    let located = resolver.resolve_type_definition(raw).unwrap();
    let mut relocated = located.clone();
    for param in &mut relocated.params {
        assert_ne!(param.span, None);
        param.span = None;
    }
    let VariantBody::Tuple(_, args) = &mut relocated.variants[0].body else {
        panic!("expected a variant with arguments");
    };
    for arg in args.iter_mut() {
        assert_ne!(arg.span, None);
        arg.span = None;
    }
    let param_ids = |def: &phox::syntax::ast::TypeDef| {
        def.params.iter().map(|param| param.id).collect::<Vec<_>>()
    };
    let ids = param_ids(&located);
    let [a, b] = ids.as_slice() else { panic!("expected two distinct type parameters") };
    assert_ne!(a, b);
    assert_eq!(args.iter().map(|arg| &arg.ty).collect::<Vec<_>>(), [&Type::Var(*b), &Type::Var(*a)]);
    assert_eq!(param_ids(&relocated), ids);
    assert_ne!(relocated, located);
    assert_eq!(relocated.variants[0].span, located.variants[0].span);
    let located_scheme = located.variants[0].as_scheme(&located.name, &ids);
    let relocated_scheme = relocated.variants[0].as_scheme(&relocated.name, &param_ids(&relocated));
    assert_eq!(relocated_scheme, located_scheme);
    use phox::typesys::Pretty;
    assert_eq!(relocated_scheme.pretty(), located_scheme.pretty());
    assert_eq!(format!("{relocated:?}"), format!("{located:?}"));
    assert_eq!(Decl::NamedType(relocated).to_string(), Decl::NamedType(located).to_string());
}

#[test]
fn annotation_span_survives_resolution_and_expression_reconstruction() {
    use phox::api::DEFAULT_USER_ROOT_MODULE_NAME;
    use phox::typesys::{ApplySubst, RenameForPretty, Repr, Subst, Var, VarNameMap};

    fn lambda_body(expr: &Expr) -> &Expr {
        let ExprBody::Abs(_, body) = &expr.body else { panic!("expected lambda") };
        body
    }

    let source = " /* é */ λx. ((x : /* λ */ a)) /* tail */";
    let mut engine = test_support::engine();
    let mut items = test_support::parse_in(&mut engine, source).unwrap();
    let ItemBody::Expr(parsed) = &items[0].body else { panic!("expected expression") };
    assert_eq!(test_support::offsets(parsed.span), (10, 33));
    let body = lambda_body(parsed);
    assert_eq!(test_support::offsets(body.span), (15, 33));
    assert_eq!(&source[15..33], "((x : /* λ */ a))");
    let annotation = body.ty_annotated.as_ref().unwrap();
    assert_eq!(test_support::offsets(annotation.span), (19, 31));
    assert_eq!(&source[annotation.span.unwrap().range().start()..annotation.span.unwrap().range().end()], ": /* λ */ a");
    let TypeAnnotationBody::Raw(raw) = &annotation.body else { panic!("expected raw annotation") };
    assert_type_span(source, raw, 30, "a");
    let unlocated = TypeAnnotation::new(annotation.body.clone());
    assert_eq!(unlocated.span, None);
    assert_ne!(&unlocated, annotation);
    assert_eq!(format!("{unlocated:?}"), format!("{annotation:?}"));
    let annotation_span = annotation.span;

    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    engine.run_items(&root, &mut items).unwrap();
    let ItemBody::Expr(compiled) = &items[0].body else { panic!("expected expression") };
    let body = lambda_body(compiled);
    let annotation = body.ty_annotated.as_ref().unwrap();
    assert_eq!(annotation.span, annotation_span);
    assert!(matches!(annotation.body, TypeAnnotationBody::Named(Type::Var(_))));
    let Some(Type::Var(var)) = body.ty else { panic!("expected inferred variable") };

    let substituted = compiled.apply_subst(&Subst::from([(Var::Ty(var), Type::int())]));
    assert_eq!(lambda_body(&substituted).ty, Some(Type::int()));
    engine.ctx.ty.unify(&Type::Var(var), &Type::int()).unwrap();
    let normalized = compiled.repr(&mut engine.ctx);
    assert_eq!(lambda_body(&normalized).ty, Some(Type::int()));
    let renamed = compiled.rename_var(&mut VarNameMap::new());
    assert!(matches!(lambda_body(&renamed).ty, Some(Type::Con(_))));
    for expr in [&substituted, &normalized, &renamed] {
        assert_eq!(lambda_body(expr).ty_annotated.as_ref(), Some(annotation));
    }
}

#[test]
fn raw_type_spans_are_syntax_metadata() {
    use phox::api::{DeclarationIndex, ImportIndex};

    let source = "a -> @[a]";
    let located = test_support::parse_type(source).unwrap();
    assert_type_span(source, &located, 0, source);
    let mut original = located.clone();
    original.span = None;
    let RawTypeBody::Fun(input, output) = &mut original.body else {
        panic!("expected function type");
    };
    assert_type_span(source, input, 0, "a");
    assert!(matches!(&input.body, RawTypeBody::VarName(name) if name.value == "a"));
    input.span = None;
    assert_type_span(source, output, 5, "@[a]");
    output.span = None;
    let RawTypeBody::Array(element) = &mut output.body else {
        panic!("expected array type");
    };
    assert_type_span(source, element, 7, "a");
    assert!(matches!(&element.body, RawTypeBody::VarName(name) if name.value == "a"));
    element.span = None;
    assert_eq!(
        RawType::new(RawTypeBody::Proc(vec![], Box::new(original.clone()))).span,
        None
    );
    assert_ne!(located, original);
    let cloned = located.clone();
    assert_eq!(cloned, located);
    assert_eq!(format!("{cloned:?}"), format!("{original:?}"));

    let declarations = DeclarationIndex::default();
    let imports = ImportIndex::default();
    let path = Path::absolute(vec!["test"]);
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(&declarations, &imports, &path, &mut context);
    let mut params = TypeParameters::new();
    let expected = resolver.resolve_type(&original, &mut params).unwrap();
    assert_eq!(resolver.resolve_type(&cloned, &mut params).unwrap(), expected);
    assert_eq!(cloned, located);
}

#[test]
fn raw_type_spans_cover_intermediate_and_grouped_nodes() {
    let source = " /* é */ (::m::F a b -> @[(@{field: (), tail: @[]}, c)] -> d) /* tail */";
    let ty = test_support::parse_type(source).unwrap();
    assert_type_span(source, &ty, 10, "(::m::F a b -> @[(@{field: (), tail: @[]}, c)] -> d)");
    let RawTypeBody::Fun(left, right) = &ty.body else { panic!("expected function") };
    assert_type_span(source, left, 11, "::m::F a b");
    let RawTypeBody::App(inner, b) = &left.body else { panic!("expected application") };
    assert_type_span(source, inner, 11, "::m::F a");
    assert_type_span(source, b, 20, "b");
    let RawTypeBody::App(con, a) = &inner.body else { panic!("expected inner application") };
    assert_type_span(source, con, 11, "::m::F");
    assert!(matches!(con.body, RawTypeBody::ConName(_)));
    assert_type_span(source, a, 18, "a");
    assert_type_span(source, right, 25, "@[(@{field: (), tail: @[]}, c)] -> d");
    let RawTypeBody::Fun(array, d) = &right.body else { panic!("expected right-associated function") };
    assert_type_span(source, d, 60, "d");
    assert_type_span(source, array, 25, "@[(@{field: (), tail: @[]}, c)]");
    let RawTypeBody::Array(tuple) = &array.body else { panic!("expected array") };
    assert_type_span(source, tuple, 27, "(@{field: (), tail: @[]}, c)");
    let RawTypeBody::Tuple(elements) = &tuple.body else { panic!("expected tuple") };
    assert_type_span(source, &elements[0], 28, "@{field: (), tail: @[]}");
    let RawTypeBody::Record(fields) = &elements[0].body else { panic!("expected record") };
    assert_type_span(source, &fields[0].ty, 37, "()");
    assert_type_span(source, &fields[1].ty, 47, "@[]");

    let source = "a /* é */ -> b /* tail */";
    let ty = test_support::parse_type(source).unwrap();
    assert_type_span(source, &ty, 0, "a /* é */ -> b");
    let RawTypeBody::Fun(a, b) = &ty.body else { panic!("expected function") };
    assert_type_span(source, a, 0, "a");
    assert_type_span(source, b, 14, "b");
}

#[test]
fn embedded_raw_types_use_offsets_in_the_full_input() {
    let source = "/* λ */ type Box a = Box @[a]; trait Echo a { echo : a -> a; }; impl Echo @[Int] { echo = λx. x; }; (1 : (F a), @{Echo (F b)})";
    let items = test_support::parse_items(source).unwrap();
    let ItemBody::Decl(Decl::RawType(def)) = &items[0].body else { panic!("expected type") };
    let RawVariantBody::Tuple(_, args) = &def.variants[0].body else { panic!("expected constructor") };
    assert_type_span(source, &args[0], 26, "@[a]");
    let ItemBody::Decl(Decl::Trait(trait_def)) = &items[1].body else { panic!("expected trait") };
    assert_type_span(source, &trait_def.members[0].ty, 54, "a -> a");
    let ItemBody::Decl(Decl::RawImpl(implementation)) = &items[2].body else { panic!("expected impl") };
    assert_type_span(source, &implementation.head.params[0], 75, "@[Int]");
    let ItemBody::Expr(tuple) = &items[3].body else { panic!("expected expression") };
    let ExprBody::Tuple(elements) = &tuple.body else { panic!("expected tuple") };
    let Some(TypeAnnotation { body: TypeAnnotationBody::Raw(annotation), .. }) = &elements[0].ty_annotated else {
        panic!("expected raw annotation");
    };
    assert_type_span(source, annotation, 107, "(F a)");
    let ExprBody::RawTraitRecord(head) = &elements[1].body else { panic!("expected trait record") };
    assert_type_span(source, &head.params[0], 121, "(F b)");
}

#[test]
fn resolves_types_and_declaration_bodies_without_compiler_integration() {
    let source = r#"
        type Pair a = Pair a a;
        trait Echo a { echo : a -> a; other : a -> a; };
        impl Echo Int { echo = \x. x : Int; other = \x. x; };
        *let identity = \x. x : Int;
        mod library { type Wrapped a = Wrapped a; trait Remote a { remote : a -> a; }; };
        use library as lib;
        0
    "#;
    let mut engine = test_support::engine();
    engine.run(source).unwrap();
    let items = test_support::parse_items(source).unwrap();
    let module = Path::absolute(vec!["__main__"]);
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(
        engine.declaration_index(),
        engine.import_index(),
        &module,
        &mut context,
    );

    let ItemBody::Decl(Decl::RawType(raw)) = &items[0].body else {
        panic!("type")
    };
    let def = resolver.resolve_type_definition(raw).unwrap();
    assert_eq!(def.name, Symbol::Unique(module.concat_str(&["Pair"])));
    let VariantBody::Tuple(_, args) = &def.variants[0].body else {
        panic!("variant")
    };
    assert_eq!(
        args.iter().map(|arg| &arg.ty).collect::<Vec<_>>(),
        vec![&Type::Var(def.params[0].id), &Type::Var(def.params[0].id)]
    );

    let ItemBody::Decl(Decl::Trait(raw)) = &items[1].body else {
        panic!("trait")
    };
    let tr = resolver.resolve_trait_definition(raw).unwrap();
    assert_eq!(
        (&tr.members[0].name, &tr.members[0].ty),
        (
            &Symbol::Method("echo".into()),
            &Type::fun(Type::Var(tr.params[0].id), Type::Var(tr.params[0].id))
        )
    );

    let ItemBody::Decl(Decl::RawImpl(raw)) = &items[2].body else {
        panic!("impl")
    };
    let implementation = resolver.resolve_impl(raw).unwrap();
    assert_eq!(implementation.head.head.name, tr.name);
    assert_eq!(implementation.members[0].name, Symbol::Method("echo".into()));
    let ExprBody::Abs(_, body) = &implementation.members[0].expr.body else {
        panic!("lambda")
    };
    assert!(matches!(body.ty_annotated, Some(TypeAnnotation { body: TypeAnnotationBody::Named(_), .. })));

    let ItemBody::Decl(Decl::RawStarlet(raw)) = &items[3].body else {
        panic!("starlet")
    };
    let starlet = resolver.resolve_starlet(raw).unwrap();
    assert_eq!(
        starlet.name,
        Symbol::Unique(module.concat_str(&["identity"]))
    );

    let mut params = TypeParameters::new();
    let ty = resolver
        .resolve_type(&test_support::parse_type("Pair a -> @[a]").unwrap(), &mut params)
        .unwrap();
    let a = Type::Var(params["a"]);
    assert_eq!(
        ty,
        Type::fun(
            Type::app(TypeExpr::Ty(Type::Con(def.name)), TypeExpr::Ty(a.clone())),
            Type::array(a.clone()),
        )
    );
    let head = RawTraitHead::new(Symbol::unresolved("Echo"), vec![RawType::new(RawTypeBody::VarName(NameOccurrence::new("a".into())))]);
    assert_eq!(
        resolver.resolve_head(&head, &mut params).unwrap().head.params,
        vec![a]
    );

    let record = resolver
        .resolve_expression(&test_support::parse_expr("@{ Echo Int }").unwrap(), &mut params)
        .unwrap();
    assert!(matches!(record.body, ExprBody::TraitRecord(_)));
    assert!(matches!(
        resolver.resolve_type(&RawType::new(RawTypeBody::ConName(NameOccurrence::new(Symbol::unresolved("Echo")))), &mut params),
        Err(ResolutionError::Unknown(_))
    ));
    let mut invalid = raw_impl(&items);
    invalid.members[0].name = "missing".into();
    assert!(matches!(
        resolver.resolve_impl(&invalid),
        Err(ResolutionError::UnknownTraitMember { .. })
    ));

    let mut imported = raw_impl(&items);
    imported.head.name = Symbol::Unresolved(Path::relative(vec!["lib", "Remote"]));
    imported.members.truncate(1);
    imported.members[0].name = "remote".into();
    let imported = resolver.resolve_impl(&imported).unwrap();
    assert_eq!(
        imported.head.head.name,
        Symbol::Unique(module.concat_str(&["library", "Remote"]))
    );
    let wrapped = RawType::new(RawTypeBody::ConName(NameOccurrence::new(Symbol::Unresolved(Path::relative(vec!["lib", "Wrapped"])))));
    assert_eq!(
        resolver.resolve_type(&wrapped, &mut params).unwrap(),
        Type::Con(Symbol::Unique(module.concat_str(&["library", "Wrapped"])))
    );

    // An impl shares variables between its head and all member expressions.
    let mut raw = raw_impl(&items);
    raw.head.params = vec![RawType::new(RawTypeBody::VarName(NameOccurrence::new("a".into())))];
    let mut annotated = Expr::unit();
    annotated.ty_annotated = Some(TypeAnnotation::new(TypeAnnotationBody::Raw(RawType::new(RawTypeBody::VarName(NameOccurrence::new("a".into()))))));
    raw.members[0].expr = Box::new(annotated.clone());
    raw.members[1].expr = Box::new(test_support::parse_expr("@{ Echo a }").unwrap());
    let first = resolver.resolve_impl(&raw).unwrap();
    let a = first.head.head.params[0].clone();
    assert_eq!(
        first.members[0].expr.ty_annotated,
        Some(TypeAnnotation::new(TypeAnnotationBody::Named(a.clone())))
    );
    let ExprBody::TraitRecord(head) = &first.members[1].expr.body else {
        panic!("record")
    };
    assert_eq!(head.head.params, vec![a.clone()]);
    let second = resolver.resolve_impl(&raw).unwrap();
    assert_ne!(second.head.head.params[0], a);

    // Expression annotations and trait records share the supplied scope.
    let mut scope = TypeParameters::new();
    let expression = Expr::tuple(vec![annotated, test_support::parse_expr("@{ Echo a }").unwrap()]);
    let resolved = resolver
        .resolve_expression(&expression, &mut scope)
        .unwrap();
    let ExprBody::Tuple(parts) = resolved.body else {
        panic!("tuple")
    };
    let ExprBody::TraitRecord(head) = &parts[1].body else {
        panic!("record")
    };
    assert_eq!(
        parts[0].ty_annotated,
        Some(TypeAnnotation::new(TypeAnnotationBody::Named(head.head.params[0].clone())))
    );
    assert_ne!(head.head.params[0], a);
}

fn raw_impl(items: &[phox::syntax::ast::Item]) -> phox::syntax::ast::RawImpl {
    let ItemBody::Decl(Decl::RawImpl(raw)) = &items[2].body else {
        panic!("impl")
    };
    raw.clone()
}

#[test]
fn resolves_nested_type_shapes_with_shared_variables() {
    let declarations = Default::default();
    let imports = Default::default();
    let module = Path::absolute(vec!["test"]);
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(&declarations, &imports, &module, &mut context);
    let mut params = TypeParameters::new();
    let raw = RawType::new(RawTypeBody::Record(vec![RawTypeField::new(
        "field".into(),
        RawType::new(RawTypeBody::Tuple(vec![
            RawType::new(RawTypeBody::VarName(NameOccurrence::new("a".into()))),
            RawType::new(RawTypeBody::Array(Box::new(RawType::new(RawTypeBody::VarName(NameOccurrence::new("a".into())))))),
        ])),
    )]));
    let ty = resolver.resolve_type(&raw, &mut params).unwrap();
    let a = Type::Var(params["a"]);
    assert_eq!(
        ty,
        Type::Record(vec![(
            "field".into(),
            Type::Tuple(vec![a.clone(), Type::array(a)])
        )])
    );
}

#[test]
fn declaration_parameter_scopes_are_copied() {
    let declarations = Default::default();
    let imports = Default::default();
    let module = Path::absolute(vec!["test"]);
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(&declarations, &imports, &module, &mut context);
    let a = RawType::new(RawTypeBody::VarName(NameOccurrence::new("a".into())));
    let b = RawType::new(RawTypeBody::VarName(NameOccurrence::new("b".into())));
    let raw = RawTypeDef {
        name: "Pair".into(),
        name_span: None,
        params: vec![RawTypeParam { name: "a".into(), span: None }],
        variants: vec![RawVariant::new(RawVariantBody::Tuple(
            "Pair".into(),
            vec![a.clone(), a.clone(), b.clone(), b.clone()],
        ))],
    };
    let resolved = resolver.resolve_type_definition(&raw).unwrap();
    let VariantBody::Tuple(_, args) = &resolved.variants[0].body else {
        panic!("tuple")
    };
    assert_eq!(args[0].ty, Type::Var(resolved.params[0].id));
    assert_eq!(args[0].ty, args[1].ty);
    // Each constructor argument gets a copy of the declared parameter map.
    assert_ne!(args[2].ty, args[3].ty);

    let member_type = RawType::new(RawTypeBody::Fun(Box::new(a), Box::new(b)));
    let raw = RawTrait {
        name: "Example".into(),
        name_span: None,
        params: vec![RawTypeParam::new("a".into())],
        members: ["first", "second"]
            .map(|name| RawTraitMember::new(name.into(), Box::new(member_type.clone())))
            .into(),
    };
    let resolved = resolver.resolve_trait_definition(&raw).unwrap();
    let Type::Fun(a1, b1) = &resolved.members[0].ty else {
        panic!("function")
    };
    let Type::Fun(a2, b2) = &resolved.members[1].ty else {
        panic!("function")
    };
    assert_eq!(**a1, Type::Var(resolved.params[0].id));
    assert_eq!(a1, a2);
    assert_ne!(b1, b2);
}

#[test]
fn independent_starlets_and_expression_scopes_allocate_in_the_supplied_context() {
    let declarations = Default::default();
    let imports = Default::default();
    let module = Path::absolute(vec!["test"]);
    let mut context = TypeContext::new();
    let mut annotated = Expr::unit();
    annotated.ty_annotated = Some(TypeAnnotation::new(TypeAnnotationBody::Raw(RawType::new(RawTypeBody::VarName(NameOccurrence::new("a".into()))))));
    let starlet = RawStarlet {
        name_span: None,
        name: "example".into(),
        expr: Box::new(annotated.clone()),
    };
    let (first, second, third) = {
        let mut resolver = TypeResolver::new(&declarations, &imports, &module, &mut context);
        let first = resolver.resolve_starlet(&starlet).unwrap().expr;
        let second = resolver.resolve_starlet(&starlet).unwrap().expr;
        let third = resolver
            .resolve_expression(&annotated, &mut TypeParameters::new())
            .unwrap();
        (first, second, third)
    };
    let ids: Vec<_> = [first, second, third]
        .into_iter()
        .map(|expr| {
            let Some(TypeAnnotation { body: TypeAnnotationBody::Named(Type::Var(id)), .. }) = expr.ty_annotated else {
                panic!("variable")
            };
            id
        })
        .collect();
    assert_ne!(ids[0], ids[1]);
    assert_ne!(ids[1], ids[2]);
    assert_ne!(ids[0], ids[2]);
    for id in ids {
        assert_eq!(context.find(id), id);
    }
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}

#[test]
fn trait_head_spans_survive_resolution_and_generalization() {
    use phox::api::DEFAULT_USER_ROOT_MODULE_NAME;
    use phox::syntax::ast::ResolvedTraitHead;
    use phox::typesys::{ApplySubst, Pretty, RenameForPretty, Repr, Subst, Var, VarNameMap};

    let mut engine = test_support::engine();
    engine.run("mod heads { trait Locate a b { locate : a -> b -> a; }; }; 0").unwrap();
    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let path = root.borrow().path();
    let text = "heads::Locate /* λ */ (a) b";
    let record_source = format!("@{{ /* é */ {text} /* end */ }}");
    let impl_source = format!(r"impl /* é */ {text} /* end */ {{ locate = \x. \y. x; }};");
    let record = test_support::parse_expr_in(&mut engine, &record_source).unwrap();
    let ExprBody::RawTraitRecord(raw_record) = &record.body else {
        panic!("expected raw trait record");
    };
    let mut items = test_support::parse_in(&mut engine, &impl_source).unwrap();
    let ItemBody::Decl(Decl::RawImpl(raw_impl)) = &items[0].body else {
        panic!("expected raw impl");
    };
    let raw_impl = raw_impl.clone();
    let check = |source: &str, raw: &RawTraitHead, start: usize| {
        let name = "heads::Locate";
        assert_eq!(test_support::offsets(raw.span), (start, start + text.len()));
        assert_eq!(&source[raw.span.unwrap().range().start()..raw.span.unwrap().range().end()], text);
        assert_eq!(test_support::offsets(raw.name_span), (start, start + name.len()));
        assert_eq!(&source[raw.name_span.unwrap().range().start()..raw.name_span.unwrap().range().end()], name);
        assert_eq!(raw.params.len(), 2);
        assert_type_span(source, &raw.params[0], start + text.find("(a)").unwrap(), "(a)");
        assert_type_span(source, &raw.params[1], start + text.len() - 1, "b");
    };
    check(&record_source, raw_record, 12);
    check(&impl_source, &raw_impl.head, 14);

    let assert_location = |head: &ResolvedTraitHead, raw: &RawTraitHead| {
        assert_eq!(head.span, raw.span);
        assert_eq!(head.name_span, raw.name_span);
        assert_eq!(head.arg_spans.len(), head.head.params.len());
        assert_eq!(head.arg_spans, raw.params.iter().map(|ty| ty.span).collect::<Vec<_>>());
    };
    let mut types = TypeContext::new();
    let mut resolver = TypeResolver::new(
        engine.declaration_index(), engine.import_index(), &path, &mut types,
    );
    let resolved = resolver.resolve_expression(&record, &mut TypeParameters::new()).unwrap();
    let ExprBody::TraitRecord(head) = &resolved.body else { panic!("expected resolved head") };
    assert_location(head, raw_record);
    assert_eq!(resolved.span, record.span);
    let named = resolver.resolve_impl(&raw_impl).unwrap();
    assert_location(&named.head, &raw_impl.head);

    let [Type::Var(first_arg), Type::Var(second_arg)] = head.head.params.as_slice() else {
        panic!("expected two type arguments to transform");
    };
    assert_ne!(first_arg, second_arg);
    let substituted_record = resolved.apply_subst(&Subst::from([(Var::Ty(*first_arg), Type::int())]));
    let renamed_record = resolved.rename_var(&mut VarNameMap::new());
    let mut record_ctx = phox::typesys::UnifiedContext::new();
    record_ctx.ty = types;
    record_ctx.ty.unify(&Type::Var(*second_arg), &Type::bool_()).unwrap();
    let normalized_record = resolved.repr(&mut record_ctx);
    for (transformed, expected_params) in [
        (substituted_record, [Type::int(), Type::Var(*second_arg)]),
        (renamed_record, [Type::Con(Symbol::local("a")), Type::Con(Symbol::local("b"))]),
        (normalized_record, [Type::Var(*first_arg), Type::bool_()]),
    ] {
        let ExprBody::TraitRecord(transformed_head) = &transformed.body else {
            panic!("expected the trait record to remain unresolved to a concrete record");
        };
        assert_eq!(transformed.span, record.span);
        assert_location(transformed_head, raw_record);
        assert_eq!(transformed_head.head.name, head.head.name);
        assert_eq!(transformed_head.head.params, expected_params);
    }

    engine.run_items(&root, &mut items).unwrap();
    let ItemBody::Decl(Decl::SchImpl(scheme)) = &items[0].body else {
        panic!("expected generalized impl");
    };
    let head = &scheme.target.head;
    assert_location(head, &raw_impl.head);
    let [Type::Var(first), Type::Var(second)] = head.head.params.as_slice() else {
        panic!("expected two generalized type variables");
    };
    assert_ne!(first, second);
    let unlocated = ResolvedTraitHead::new(head.head.clone());
    assert_eq!((unlocated.span, unlocated.name_span), (None, None));
    assert_eq!(unlocated.arg_spans, vec![None; 2]);
    assert_ne!(&unlocated, head);
    assert_eq!(unlocated.head, head.head);
    assert_eq!(format!("{unlocated:?}"), format!("{head:?}"));
    assert_eq!(unlocated.pretty(), head.pretty());
    let mut relocated = scheme.clone();
    relocated.target.head = unlocated;
    assert_eq!(relocated.pretty(), scheme.pretty());

    let substituted = scheme.target.apply_subst(&Subst::from([(Var::Ty(*first), Type::int())]));
    let renamed = scheme.target.rename_var(&mut VarNameMap::new());
    let normalized = scheme.target.repr(&mut engine.ctx);
    assert_eq!(substituted.head.head.params, vec![Type::int(), Type::Var(*second)]);
    assert_ne!(renamed.head.head.params, head.head.params);
    for transformed in [&substituted, &renamed, &normalized] {
        assert_location(&transformed.head, &raw_impl.head);
    }
}

#[test]
fn trait_and_impl_member_spans_survive_compilation() {
    use phox::api::DEFAULT_USER_ROOT_MODULE_NAME;
    use phox::reference_resolution::ResolvedItemBody;
    use phox::typesys::{ApplySubst, RenameForPretty, Repr, Subst, VarNameMap};

    let source = r"/* é */ trait MemberSpan a b {
    /* α */ take_left /* β */ : a -> b -> a /* end */;
    take_right : a -> b -> b;
};
impl MemberSpan a b {
    take_left /* γ */ = \x. \y. x /* end */;
    take_right = \x. \y. y;
};
(take_left 5 true, take_right 7 false)";
    let check = |span: Option<phox::source::SourceSpan>, start: usize, text: &str| {
        let span = test_support::offsets(span);
        assert_eq!(span, (start, start + text.len()), "{text}");
        assert_eq!(&source[span.0..span.1], text);
    };
    let mut engine = test_support::engine();
    let parsed = test_support::parse_in(&mut engine, source).unwrap();
    let ItemBody::Decl(Decl::Trait(raw_trait)) = &parsed[0].body else {
        panic!("expected raw trait");
    };
    let ItemBody::Decl(Decl::RawImpl(raw_impl)) = &parsed[1].body else {
        panic!("expected raw impl");
    };
    check(raw_trait.name_span, 15, "MemberSpan");
    assert_eq!(raw_trait.params.len(), 2);
    check(raw_trait.params[0].span, 26, "a");
    check(raw_trait.params[1].span, 28, "b");

    for (member, start, text, ty_start, ty) in [
        (&raw_trait.members[0], 45, "take_left /* β */ : a -> b -> a", 66, "a -> b -> a"),
        (&raw_trait.members[1], 93, "take_right : a -> b -> b", 106, "a -> b -> b"),
    ] {
        check(member.span, start, text);
        check(member.name_span, start, &member.name);
        check(member.ty.span, ty_start, ty);
    }
    for (member, start, text, expr_start, expr) in [
        (&raw_impl.members[0], 148, r"take_left /* γ */ = \x. \y. x", 169, r"\x. \y. x"),
        (&raw_impl.members[1], 194, r"take_right = \x. \y. y", 207, r"\x. \y. y"),
    ] {
        check(member.span, start, text);
        check(member.name_span, start, &member.name);
        check(member.expr.span, expr_start, expr);
    }

    let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
    let mut compiled = parsed.clone();
    let (value, _) = engine.run_items(&root, &mut compiled).unwrap();
    assert_eq!(value.to_string(), "(5, false)");
    let ItemBody::Decl(Decl::SchImpl(scheme)) = &compiled[1].body else {
        panic!("expected generalized impl");
    };
    assert_eq!(compiled[1].span, parsed[1].span);

    let path = root.borrow().path();
    let mut ctx = TypeContext::new();
    let mut resolver = TypeResolver::new(engine.declaration_index(), engine.import_index(), &path, &mut ctx);
    let resolved = resolver.resolve_module_tree(&parsed, &Default::default()).unwrap();
    let ResolvedItemBody::Trait(named_trait) = &resolved[0].body else { panic!("expected named trait") };
    let ResolvedItemBody::Impl(named_impl) = &resolved[1].body else { panic!("expected named impl") };
    assert_eq!(resolved[0].span, parsed[0].span);
    assert_eq!(resolved[1].span, parsed[1].span);
    assert_eq!(named_trait.name_span, raw_trait.name_span);
    assert_eq!(named_trait.params.iter().map(|param| param.span).collect::<Vec<_>>(),
        raw_trait.params.iter().map(|param| param.span).collect::<Vec<_>>());
    assert_eq!(named_trait.members.len(), 2);
    for (named, raw) in named_trait.members.iter().zip(&raw_trait.members) {
        assert_eq!((named.span, named.name_span, named.ty_span), (raw.span, raw.name_span, raw.ty.span));
    }
    assert_eq!(named_impl.members.len(), 2);
    for (named, raw) in named_impl.members.iter().zip(&raw_impl.members) {
        assert_eq!((named.span, named.name_span, named.expr.span), (raw.span, raw.name_span, raw.expr.span));
    }

    let (_, instantiated) = scheme.instantiate(&mut engine.ctx);
    let normalized = scheme.target.repr(&mut engine.ctx);
    let renamed = scheme.target.rename_var(&mut VarNameMap::new());
    let first = scheme.vars[0];
    let substituted = scheme.target.apply_subst(&Subst::from([(first, Type::int())]));
    assert_ne!(instantiated.members[0].ty, scheme.target.members[0].ty);
    assert_ne!(substituted.members[0].ty, scheme.target.members[0].ty);
    for implementation in [&scheme.target, &instantiated, &normalized, &renamed, &substituted] {
        assert_eq!(implementation.members.len(), 2);
        for (typed, raw) in implementation.members.iter().zip(&raw_impl.members) {
            assert_eq!((typed.span, typed.name_span, typed.expr.span), (raw.span, raw.name_span, raw.expr.span));
        }
    }

    let mut relocated = scheme.clone();
    relocated.target.members[0].span = None;
    relocated.target.members[0].name_span = None;
    assert_ne!(relocated.target, scheme.target);
    assert_eq!(relocated.pretty(), scheme.pretty());
    assert_eq!(relocated.prettry_all(), scheme.prettry_all());
    assert_eq!(format!("{relocated:?}"), format!("{scheme:?}"));
    assert_eq!(relocated.target.to_string(), scheme.target.to_string());
}

#[test]
fn record_type_field_spans_are_syntax_only() {
    let source = "/* é */ @{ inner /* α */ : @{ leaf: a }, tail: b }";
    let original = test_support::parse_type(source).unwrap();
    let mut relocated = original.clone();
    let RawTypeBody::Record(fields) = &mut relocated.body else { panic!("expected record type") };
    assert_eq!(fields.len(), 2);
    let check = |span: Option<phox::source::SourceSpan>, start: usize, text: &str| {
        let span = test_support::offsets(span);
        assert_eq!(span, (start, start + text.len()), "{text}");
        assert_eq!(&source[span.0..span.1], text);
    };
    check(fields[0].span, 12, "inner /* α */ : @{ leaf: a }");
    check(fields[0].name_span, 12, "inner");
    check(fields[1].span, 43, "tail: b");
    check(fields[1].name_span, 43, "tail");
    let RawTypeBody::Record(nested) = &mut fields[0].ty.body else { panic!("expected nested type") };
    check(nested[0].span, 32, "leaf: a");
    check(nested[0].name_span, 32, "leaf");
    nested[0].span = None;
    nested[0].name_span = None;
    for field in fields {
        field.span = None;
        field.name_span = None;
    }
    assert_ne!(original, relocated);
    assert_eq!(format!("{original:?}"), format!("{relocated:?}"));
    let declarations = Default::default();
    let imports = Default::default();
    let path = Path::absolute(vec!["test"]);
    let mut types = TypeContext::new();
    let mut resolver = TypeResolver::new(&declarations, &imports, &path, &mut types);
    let mut params = TypeParameters::new();
    let original_type = resolver.resolve_type(&original, &mut params).unwrap();
    let relocated_type = resolver.resolve_type(&relocated, &mut params).unwrap();
    assert_eq!(original_type, relocated_type);
}

#[test]
fn type_names_exclude_grouping() {
    let source = "/* é */ (a)";
    let ty = test_support::parse_type(source).unwrap();
    let RawTypeBody::VarName(name) = &ty.body else { panic!("expected type variable") };
    assert_type_span(source, &ty, 9, "(a)");
    assert_eq!(name.value, "a");
    assert_eq!(test_support::offsets(name.span), (10, 11));
    assert_eq!(&source[name.span.unwrap().range().start()..name.span.unwrap().range().end()], "a");

    let source = "/* é */ (::m::SomeType)";
    let ty = test_support::parse_type(source).unwrap();
    let RawTypeBody::ConName(name) = &ty.body else { panic!("expected type constructor") };
    assert_type_span(source, &ty, 9, "(::m::SomeType)");
    assert_eq!(name.value, Symbol::Unresolved(Path::absolute(vec!["m", "SomeType"])));
    assert_eq!(test_support::offsets(name.span), (10, 23));
    assert_eq!(&source[name.span.unwrap().range().start()..name.span.unwrap().range().end()], "::m::SomeType");
}
