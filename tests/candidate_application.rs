use phox::api::{
    parse_expr, CandidateApplicationError as ApplyError, DeclarationNamespace as Ns, PhoxEngine,
    StarletCandidates,
};
use phox::module::{Path, Symbol};
use phox::reference_resolution::TypeResolver;
use phox::syntax::ast::{Expr, ExprBody, Lit, TypedStarlet};
use phox::typesys::{apply_trait_impls_expr, make_record_from_trait, solve, Constraint, Scheme, SchemeTemplate, Type, TypeContext};
use phox::api::SpecializedCache;

fn integer_body(expr: &Expr) -> i64 {
    match &expr.body {
        ExprBody::Lit(Lit::Int(n)) => *n,
        ExprBody::Abs(_, body) => integer_body(body),
        ExprBody::If(_, then_branch, _) => integer_body(then_branch),
        body => panic!("expected integer body, got {body:?}"),
    }
}

#[test]
fn restricted_members_and_records_use_only_the_selected_owner_and_impl() {
    let mut engine = PhoxEngine::new();
    engine
        .run(
            r#"
        trait E3Int a { e3_shared : a -> Int; };
        trait E3Bool a { e3_shared : a -> Int; };
        impl E3Int Int { e3_shared = \x. 11; };
        impl E3Bool Bool { e3_shared = \x. 22; };
        trait E3Record a { e3_left : a -> Int; e3_right : a -> Int; };
        impl E3Record Int { e3_left = \x. 31; e3_right = \x. 32; };
        impl E3Record Bool { e3_left = \x. 41; e3_right = \x. 42; };
        trait E3Other a { e3_left : a -> Int; e3_right : a -> Int; };
        impl E3Other Bool { e3_left = \x. 91; e3_right = \x. 92; };
        *let e3_choice = \x. x + 1;
        *let e3_choice = \x. if (x) 61 else 62;
        0
    "#,
        )
        .unwrap();
    let root = Path::absolute(vec!["__main__"]);
    let owner = |name: &str| Symbol::Unique(root.concat_str(&[name]));
    let ids = engine
        .declaration_index()
        .ids_in_namespace(&root, Ns::TraitMember, "e3_shared");
    let by_owner = |name: &str| {
        ids.iter()
            .find(|id| {
                engine.declaration_index().get(id).unwrap().owner.as_ref() == Some(&owner(name))
            })
            .unwrap()
            .clone()
    };
    let int_id = by_owner("E3Int");
    let bool_id = by_owner("E3Bool");
    let registry = StarletCandidates::default();
    let restricted = engine
        .overload_candidates(&[int_id.clone()], &registry)
        .unwrap();
    let both = engine
        .overload_candidates(&[int_id, bool_id.clone()], &registry)
        .unwrap();
    let bool_type = Type::fun(Type::bool_(), Type::int());
    assert_eq!(
        engine.constrain_overload_candidates(&restricted, &bool_type),
        Err(ApplyError::NoMatchingCandidate)
    );
    assert_eq!(
        engine
            .constrain_overload_candidates(&both, &bool_type)
            .unwrap(),
        bool_id
    );
    assert_eq!(
        engine.apply_overload_candidates(&restricted, &bool_type),
        Err(ApplyError::NoMatchingCandidate)
    );
    let applied = engine.apply_overload_candidates(&both, &bool_type).unwrap();
    assert_eq!(applied.id, bool_id);
    assert_eq!(applied.owner, Some(owner("E3Bool")));
    assert_eq!(integer_body(&applied.expression), 22);

    // Compare the standalone application with the legacy expression path.
    let module = engine.roots.get("__main__").unwrap();
    let member = Symbol::trait_member("e3_shared");
    let mut legacy = Expr {
        span: (0, 0),
        body: ExprBody::Var(member.clone()),
        ty: Some(bool_type.clone()),
        ty_annotated: None,
        overload_site: None,
    };
    apply_trait_impls_expr(&mut engine, &module, &mut legacy).unwrap();
    assert_eq!(integer_body(&legacy), integer_body(&applied.expression));

    // A legacy cache entry has no candidate identity. The standalone
    // adapter must not use it to reintroduce an excluded owner.
    let key = SpecializedCache::make_key(&member, &bool_type);
    engine.cache.register(key, parse_expr(r"\x. 999").unwrap().body);
    assert_eq!(
        engine.apply_overload_candidates(&restricted, &bool_type),
        Err(ApplyError::NoMatchingCandidate)
    );
    assert_eq!(
        integer_body(&engine.apply_overload_candidates(&both, &bool_type).unwrap().expression),
        22
    );

    // Each field identifies the head type. All fields must come from one impl.
    let mut types = TypeContext::new();
    for (source, expected) in [
        ("@{ E3Record Int }", [31, 32]),
        ("@{ E3Record Bool }", [41, 42]),
    ] {
        let mut resolver = TypeResolver::new(
            engine.declaration_index(),
            engine.import_index(),
            &root,
            &mut types,
        );
        let resolved = resolver
            .resolve_expression(&parse_expr(source).unwrap(), &mut Default::default())
            .unwrap();
        let ExprBody::TraitRecord(head) = resolved.body else {
            panic!("expected trait record")
        };
        assert_eq!(head.name, owner("E3Record"));
        let field_type = Type::fun(head.params[0].clone(), Type::int());
        let record_type = Type::Record(vec![
            ("e3_left".into(), field_type.clone()),
            ("e3_right".into(), field_type),
        ]);
        let ExprBody::Record(fields) = engine.apply_trait_record(&head, &record_type).unwrap()
        else {
            panic!("expected record")
        };
        let get = |name: &str| integer_body(&fields.iter().find(|(n, _)| n == name).unwrap().1);
        assert_eq!([get("e3_left"), get("e3_right")], expected);
        let ExprBody::Record(legacy_fields) =
            make_record_from_trait(&mut engine, &head, &record_type).unwrap()
        else {
            panic!("expected legacy record")
        };
        let legacy_get = |name: &str| integer_body(&legacy_fields.iter().find(|(n, _)| n == name).unwrap().1);
        assert_eq!([legacy_get("e3_left"), legacy_get("e3_right")], expected);
    }

    let choices = engine
        .declaration_index()
        .ids_in_namespace(&root, Ns::Starlet, "e3_choice");
    assert_eq!(choices.len(), 2);
    let mut registry = StarletCandidates::default();
    let bodies = [r"\x. x + 1", r"\x. if (x) 61 else 62"];
    let types = [
        Type::fun(Type::int(), Type::int()),
        Type::fun(Type::bool_(), Type::int()),
    ];
    // These fixtures pair each source occurrence with its template at
    // registration, as the compiler will do when it types that declaration.
    for i in 0..2 {
        let template = SchemeTemplate::new(Scheme::mono(TypedStarlet {
            name: owner("e3_choice"),
            expr: parse_expr(bodies[i]).unwrap(),
            ty: types[i].clone(),
        }));
        registry.register(&engine, &choices[i], template).unwrap();
    }
    let first = engine
        .overload_candidates(&choices[..1], &registry)
        .unwrap();
    let all = engine.overload_candidates(&choices, &registry).unwrap();
    let symbol = owner("e3_choice");
    let schemes = first.iter().map(|c| c.inference_scheme()).collect();
    assert!(solve(
        &mut engine,
        vec![Constraint::overloaded(&symbol, &types[1], &schemes)]
    )
    .is_err());
    assert_eq!(
        engine.constrain_overload_candidates(&first, &types[1]),
        Err(ApplyError::NoMatchingCandidate)
    );
    assert_eq!(
        engine
            .constrain_overload_candidates(&all, &types[1])
            .unwrap(),
        choices[1]
    );
    assert_eq!(
        engine.apply_overload_candidates(&first, &types[1]),
        Err(ApplyError::NoMatchingCandidate)
    );
    let applied = engine.apply_overload_candidates(&all, &types[1]).unwrap();
    assert_eq!(applied.id, choices[1]);
    assert_eq!(applied.expression.body, parse_expr(bodies[1]).unwrap().body);

    let mut legacy_starlet = Expr {
        span: (0, 0),
        body: ExprBody::Var(symbol),
        ty: Some(types[1].clone()),
        ty_annotated: None,
        overload_site: None,
    };
    apply_trait_impls_expr(&mut engine, &module, &mut legacy_starlet).unwrap();
    assert_eq!(integer_body(&legacy_starlet), 61);
    assert_eq!(integer_body(&applied.expression), integer_body(&legacy_starlet));
}
