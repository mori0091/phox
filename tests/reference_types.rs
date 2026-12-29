use phox::api::{parse_expr, parse_items, parse_type};
use phox::module::{Path, Symbol};
use phox::reference_resolution::{ResolutionError, TypeParameters, TypeResolver};
use phox::syntax::ast::{
    Decl, Expr, ExprBody, ItemBody, RawStarlet, RawTrait, RawTraitHead, RawTraitMember, RawType, RawTypeBody,
    RawTypeDef, RawVariant, TypeAnnotation, Variant,
};
use phox::typesys::{Type, TypeContext, TypeExpr};

fn assert_type_span(source: &str, ty: &RawType, start: usize, text: &str) {
    assert_eq!(ty.span, (start, start + text.len()));
    assert_eq!(&source[ty.span.0..ty.span.1], text);
}

#[test]
fn raw_type_spans_are_syntax_metadata() {
    use phox::api::{DeclarationIndex, ImportIndex};

    let source = "a -> @[a]";
    let located = parse_type(source).unwrap();
    assert_type_span(source, &located, 0, source);
    let mut original = located.clone();
    original.span = (0, 0);
    let RawTypeBody::Fun(input, output) = &mut original.body else {
        panic!("expected function type");
    };
    assert_type_span(source, input, 0, "a");
    assert_eq!(input.body, RawTypeBody::VarName("a".into()));
    input.span = (0, 0);
    assert_type_span(source, output, 5, "@[a]");
    output.span = (0, 0);
    let RawTypeBody::Array(element) = &mut output.body else {
        panic!("expected array type");
    };
    assert_type_span(source, element, 7, "a");
    assert_eq!(element.body, RawTypeBody::VarName("a".into()));
    element.span = (0, 0);
    assert_eq!(
        RawType::new(RawTypeBody::Proc(vec![], Box::new(original.clone()))).span,
        (0, 0)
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
    let ty = parse_type(source).unwrap();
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
    assert_type_span(source, &fields[0].1, 37, "()");
    assert_type_span(source, &fields[1].1, 47, "@[]");

    let source = "a /* é */ -> b /* tail */";
    let ty = parse_type(source).unwrap();
    assert_type_span(source, &ty, 0, "a /* é */ -> b");
    let RawTypeBody::Fun(a, b) = &ty.body else { panic!("expected function") };
    assert_type_span(source, a, 0, "a");
    assert_type_span(source, b, 14, "b");
}

#[test]
fn embedded_raw_types_use_offsets_in_the_full_input() {
    let source = "/* λ */ type Box a = Box @[a]; trait Echo a { echo : a -> a; }; impl Echo @[Int] { echo = λx. x; }; (1 : (F a), @{Echo (F b)})";
    let items = parse_items(source).unwrap();
    let ItemBody::Decl(Decl::RawType(def)) = &items[0].body else { panic!("expected type") };
    let RawVariant::Tuple(_, args) = &def.variants[0] else { panic!("expected constructor") };
    assert_type_span(source, &args[0], 26, "@[a]");
    let ItemBody::Decl(Decl::Trait(trait_def)) = &items[1].body else { panic!("expected trait") };
    assert_type_span(source, &trait_def.members[0].ty, 54, "a -> a");
    let ItemBody::Decl(Decl::RawImpl(implementation)) = &items[2].body else { panic!("expected impl") };
    assert_type_span(source, &implementation.params[0], 75, "@[Int]");
    let ItemBody::Expr(tuple) = &items[3].body else { panic!("expected expression") };
    let ExprBody::Tuple(elements) = &tuple.body else { panic!("expected tuple") };
    let Some(TypeAnnotation::Raw(annotation)) = &elements[0].ty_annotated else {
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
    let items = parse_items(source).unwrap();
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
    let Variant::Tuple(_, args) = &def.variants[0] else {
        panic!("variant")
    };
    assert_eq!(
        args,
        &vec![Type::Var(def.params[0]), Type::Var(def.params[0])]
    );

    let ItemBody::Decl(Decl::Trait(raw)) = &items[1].body else {
        panic!("trait")
    };
    let tr = resolver.resolve_trait_definition(raw).unwrap();
    assert_eq!(
        tr.members[0],
        (
            Symbol::Method("echo".into()),
            Type::fun(Type::Var(tr.params[0]), Type::Var(tr.params[0]))
        )
    );

    let ItemBody::Decl(Decl::RawImpl(raw)) = &items[2].body else {
        panic!("impl")
    };
    let implementation = resolver.resolve_impl(raw).unwrap();
    assert_eq!(implementation.head.name, tr.name);
    assert_eq!(implementation.members[0].0, Symbol::Method("echo".into()));
    let ExprBody::Abs(_, body) = &implementation.members[0].1.body else {
        panic!("lambda")
    };
    assert!(matches!(body.ty_annotated, Some(TypeAnnotation::Named(_))));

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
        .resolve_type(&parse_type("Pair a -> @[a]").unwrap(), &mut params)
        .unwrap();
    let a = Type::Var(params["a"]);
    assert_eq!(
        ty,
        Type::fun(
            Type::app(TypeExpr::Ty(Type::Con(def.name)), TypeExpr::Ty(a.clone())),
            Type::array(a.clone()),
        )
    );
    let head = RawTraitHead {
        name: Symbol::unresolved("Echo"),
        params: vec![RawType::new(RawTypeBody::VarName("a".into()))],
    };
    assert_eq!(
        resolver.resolve_head(&head, &mut params).unwrap().params,
        vec![a]
    );

    let record = resolver
        .resolve_expression(&parse_expr("@{ Echo Int }").unwrap(), &mut params)
        .unwrap();
    assert!(matches!(record.body, ExprBody::TraitRecord(_)));
    assert!(matches!(
        resolver.resolve_type(&RawType::new(RawTypeBody::ConName(Symbol::unresolved("Echo"))), &mut params),
        Err(ResolutionError::Unknown(_))
    ));
    let mut invalid = raw_impl(&items);
    invalid.members[0].name = "missing".into();
    assert!(matches!(
        resolver.resolve_impl(&invalid),
        Err(ResolutionError::UnknownTraitMember { .. })
    ));

    let mut imported = raw_impl(&items);
    imported.name = Symbol::Unresolved(Path::relative(vec!["lib", "Remote"]));
    imported.members.truncate(1);
    imported.members[0].name = "remote".into();
    let imported = resolver.resolve_impl(&imported).unwrap();
    assert_eq!(
        imported.head.name,
        Symbol::Unique(module.concat_str(&["library", "Remote"]))
    );
    let wrapped = RawType::new(RawTypeBody::ConName(Symbol::Unresolved(Path::relative(vec!["lib", "Wrapped"]))));
    assert_eq!(
        resolver.resolve_type(&wrapped, &mut params).unwrap(),
        Type::Con(Symbol::Unique(module.concat_str(&["library", "Wrapped"])))
    );

    // An impl shares variables between its head and all member expressions.
    let mut raw = raw_impl(&items);
    raw.params = vec![RawType::new(RawTypeBody::VarName("a".into()))];
    let mut annotated = Expr::unit();
    annotated.ty_annotated = Some(TypeAnnotation::Raw(RawType::new(RawTypeBody::VarName("a".into()))));
    raw.members[0].expr = Box::new(annotated.clone());
    raw.members[1].expr = Box::new(parse_expr("@{ Echo a }").unwrap());
    let first = resolver.resolve_impl(&raw).unwrap();
    let a = first.head.params[0].clone();
    assert_eq!(
        first.members[0].1.ty_annotated,
        Some(TypeAnnotation::Named(a.clone()))
    );
    let ExprBody::TraitRecord(head) = &first.members[1].1.body else {
        panic!("record")
    };
    assert_eq!(head.params, vec![a.clone()]);
    let second = resolver.resolve_impl(&raw).unwrap();
    assert_ne!(second.head.params[0], a);

    // Expression annotations and trait records share the supplied scope.
    let mut scope = TypeParameters::new();
    let expression = Expr::tuple(vec![annotated, parse_expr("@{ Echo a }").unwrap()]);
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
        Some(TypeAnnotation::Named(head.params[0].clone()))
    );
    assert_ne!(head.params[0], a);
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
    let raw = RawType::new(RawTypeBody::Record(vec![(
        "field".into(),
        RawType::new(RawTypeBody::Tuple(vec![
            RawType::new(RawTypeBody::VarName("a".into())),
            RawType::new(RawTypeBody::Array(Box::new(RawType::new(RawTypeBody::VarName("a".into()))))),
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
    let a = RawType::new(RawTypeBody::VarName("a".into()));
    let b = RawType::new(RawTypeBody::VarName("b".into()));
    let raw = RawTypeDef {
        name: "Pair".into(),
        params: vec!["a".into()],
        variants: vec![RawVariant::Tuple(
            "Pair".into(),
            vec![a.clone(), a.clone(), b.clone(), b.clone()],
        )],
    };
    let resolved = resolver.resolve_type_definition(&raw).unwrap();
    let Variant::Tuple(_, args) = &resolved.variants[0] else {
        panic!("tuple")
    };
    assert_eq!(args[0], Type::Var(resolved.params[0]));
    assert_eq!(args[0], args[1]);
    // Each constructor argument gets a copy of the declared parameter map.
    assert_ne!(args[2], args[3]);

    let member_type = RawType::new(RawTypeBody::Fun(Box::new(a), Box::new(b)));
    let raw = RawTrait {
        name: "Example".into(),
        params: vec!["a".into()],
        members: ["first", "second"]
            .map(|name| RawTraitMember {
                name: name.into(),
                ty: Box::new(member_type.clone()),
            })
            .into(),
    };
    let resolved = resolver.resolve_trait_definition(&raw).unwrap();
    let Type::Fun(a1, b1) = &resolved.members[0].1 else {
        panic!("function")
    };
    let Type::Fun(a2, b2) = &resolved.members[1].1 else {
        panic!("function")
    };
    assert_eq!(**a1, Type::Var(resolved.params[0]));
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
    annotated.ty_annotated = Some(TypeAnnotation::Raw(RawType::new(RawTypeBody::VarName("a".into()))));
    let starlet = RawStarlet {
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
            let Some(TypeAnnotation::Named(Type::Var(id))) = expr.ty_annotated else {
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
