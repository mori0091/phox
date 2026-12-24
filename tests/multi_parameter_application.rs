use phox::api::{CandidateApplicationError, DeclarationNamespace, OverloadCandidate, PhoxEngine, StarletCandidates};
use phox::module::{Path, Symbol};
use phox::syntax::ast::{Expr, ExprBody, Lit};
use phox::typesys::{
    solve_with_residual_and_selections, ApplySubst, ImplEnv, OverloadSiteId, Repr, Type,
};

fn integer_body(expr: &Expr) -> i64 {
    match &expr.body {
        ExprBody::Lit(Lit::Int(n)) => *n,
        ExprBody::Abs(_, body) => integer_body(body),
        body => panic!("expected integer body, got {body:?}"),
    }
}

#[test]
fn split_trait_members_and_hidden_head_parameters() {
    let mut engine = PhoxEngine::new();
    engine.run(r#"
        trait SplitApplyE3 a b {
            split_foo_e3 : a -> Int;
            split_bar_e3 : b -> Int;
        };
        impl SplitApplyE3 Int Bool {
            split_foo_e3 = \x. 101;
            split_bar_e3 = \x. 102;
        };
        impl SplitApplyE3 Bool Int {
            split_foo_e3 = \x. 201;
            split_bar_e3 = \x. 202;
        };
        trait HiddenApplyE3 a b {
            hidden_foo_e3 : a -> Int;
            hidden_bar_e3 : b -> Int;
        };
        impl HiddenApplyE3 Int Bool {
            hidden_foo_e3 = \x. 301;
            hidden_bar_e3 = \x. 302;
        };
        impl HiddenApplyE3 Int Int {
            hidden_foo_e3 = \x. 401;
            hidden_bar_e3 = \x. 402;
        };
        trait PolyHeadE4d a b {
            poly_first_e4d : a -> Int;
            poly_second_e4d : b -> Int;
        };
        impl PolyHeadE4d a b {
            poly_first_e4d = \x. 501;
            poly_second_e4d = \x. 502;
        };
        *let poly_star_e4d = \x. x;
        0
    "#).unwrap();
    let root = Path::absolute(vec!["__main__"]);
    let owner = Symbol::Unique(root.concat_str(&["SplitApplyE3"]));
    let expected = Type::fun(Type::int(), Type::int());
    for (name, expected_head, expected_value) in [
        ("split_foo_e3", vec![Type::int(), Type::bool_()], 101),
        ("split_bar_e3", vec![Type::bool_(), Type::int()], 202),
    ] {
        let ids = engine.declaration_index().ids_in_namespace(&root, DeclarationNamespace::TraitMember, name);
        let candidates = engine.overload_candidates(&ids, &StarletCandidates::default()).unwrap();
        let symbol = Symbol::Method(name.into());
        // Inspect the same impl-derived schemes supplied to the solver.
        let mut heads = Vec::new();
        for implementation in engine.impl_env.get_by_name(&owner) {
            let scheme = implementation.scheme_ref().get_member_scheme(&Symbol::trait_member(name)).unwrap();
            let mut trial = engine.ctx.clone();
            let scheme = scheme.fresh_copy(&mut trial);
            let (constraints, ty) = scheme.instantiate(&mut trial);
            if trial.ty.unify(&ty, &expected).is_ok() {
                heads.push(constraints.primary.unwrap().repr(&mut trial).params);
            }
        }
        assert_eq!(heads, vec![expected_head.clone()]);
        let constraint = OverloadCandidate::resolved_constraint(
            &engine, OverloadSiteId(30), &symbol, &expected, &candidates,
        ).unwrap();
        let (pending, selections) = solve_with_residual_and_selections(&mut engine, vec![constraint]).unwrap();
        assert!(pending.is_empty());
        assert_eq!(selections[0].declaration, ids[0]);
        let selected_impl = selections[0].implementation.as_ref().unwrap();
        let handles = engine.impl_env.handles_by_name(&owner);
        assert!(handles.contains(selected_impl));
        assert_eq!(selected_impl.template().scheme_ref().target.head.params, expected_head);
        let applied = engine.apply_overload_candidates(&candidates, &expected).unwrap();
        assert_eq!(applied.id, selections[0].declaration);
        assert_eq!(applied.owner, Some(owner.clone()));
        assert_eq!(integer_body(&applied.expression), expected_value);
    }

    // The first member cannot distinguish the second parameter. Both impls
    // share one member DeclarationId, so an ID alone cannot distinguish them.
    let ids = engine.declaration_index().ids_in_namespace(&root, DeclarationNamespace::TraitMember, "hidden_foo_e3");
    let candidates = engine.overload_candidates(&ids, &StarletCandidates::default()).unwrap();
    let constraint = OverloadCandidate::resolved_constraint(
        &engine, OverloadSiteId(31), &Symbol::Method("hidden_foo_e3".into()), &expected, &candidates,
    ).unwrap();
    let (pending, selections) = solve_with_residual_and_selections(&mut engine, vec![constraint]).unwrap();
    assert!(selections.is_empty());
    assert!(!pending.is_empty());
    assert!(matches!(engine.apply_overload_candidates(&candidates, &expected),
        Err(CandidateApplicationError::AmbiguousCandidates(_))));

    // The member type fixes only the first parameter. The second still
    // belongs to the same instantiation as the impl head and other members.
    let ids = engine.declaration_index().ids_in_namespace(&root, DeclarationNamespace::TraitMember, "poly_first_e4d");
    let candidates = engine.overload_candidates(&ids, &StarletCandidates::default()).unwrap();
    let constraint = OverloadCandidate::resolved_constraint(
        &engine, OverloadSiteId(32), &Symbol::Method("poly_first_e4d".into()), &expected, &candidates,
    ).unwrap();
    let (pending, selections) = solve_with_residual_and_selections(&mut engine, vec![constraint]).unwrap();
    assert!(pending.is_empty());
    let selection = &selections[0];
    let handle = selection.implementation.as_ref().unwrap();
    let template = handle.template();
    let original_impl = template.clone();
    assert_eq!(selection.substitution.len(), template.scheme_ref().vars.len());
    let instantiated = template.scheme_ref().target.apply_subst(&selection.substitution);
    let second = instantiated.head.params[1].clone();
    engine.ctx.ty.unify(&second, &Type::bool_()).unwrap();
    let subst = selection.resolved_substitution(&mut engine.ctx);
    let specialized = template.scheme_ref().target.apply_subst(&subst).repr(&mut engine.ctx);
    assert_eq!(specialized.head.params, vec![Type::int(), Type::bool_()]);
    assert_eq!(specialized.members[0].2, Type::fun(Type::int(), Type::int()));
    assert_eq!(specialized.members[1].2, Type::fun(Type::bool_(), Type::int()));
    assert!(specialized.members[1].1.ty.is_some());

    let constraint = OverloadCandidate::resolved_constraint(
        &engine, OverloadSiteId(33), &Symbol::Method("poly_first_e4d".into()),
        &Type::fun(Type::bool_(), Type::int()), &candidates,
    ).unwrap();
    let (pending, second_selections) = solve_with_residual_and_selections(&mut engine, vec![constraint]).unwrap();
    assert!(pending.is_empty());
    let second_selection = &second_selections[0];
    assert_eq!(second_selection.implementation.as_ref(), Some(handle));
    let second_impl = template.scheme_ref().target
        .apply_subst(&second_selection.resolved_substitution(&mut engine.ctx)).repr(&mut engine.ctx);
    assert_eq!(second_impl.head.params[0], Type::bool_());
    assert_eq!(specialized.head.params, vec![Type::int(), Type::bool_()]);
    assert_eq!(*template, original_impl);

    // Equal template contents registered in a different environment have
    // distinct identities. Clones of one handle retain its identity.
    let mut other_env = ImplEnv::new();
    assert!(other_env.insert(template.clone()));
    let other = other_env.handles_by_name(&template.scheme_ref().target.head.name).pop().unwrap();
    assert_ne!(*handle, other);
    assert_eq!(*handle, handle.clone());
    assert_eq!(handle.template(), other.template());

    let star_ids = engine.declaration_index().ids_in_namespace(&root, DeclarationNamespace::Starlet, "poly_star_e4d");
    let star_symbol = Symbol::Unique(root.concat_str(&["poly_star_e4d"]));
    let star_template = engine.starlet_env.get_by_name(&star_symbol).pop().unwrap();
    let original_star = star_template.clone();
    let mut registry = StarletCandidates::default();
    registry.register(&engine, &star_ids[0], star_template.clone()).unwrap();
    let stars = engine.overload_candidates(&star_ids, &registry).unwrap();
    let mut instances = Vec::new();
    for ty in [Type::int(), Type::bool_()] {
        let constraint = OverloadCandidate::resolved_constraint(
            &engine, OverloadSiteId(34 + instances.len() as u64), &star_symbol,
            &Type::fun(ty.clone(), ty.clone()), &stars,
        ).unwrap();
        let (pending, selected) = solve_with_residual_and_selections(&mut engine, vec![constraint]).unwrap();
        assert!(pending.is_empty());
        assert_eq!(selected[0].declaration, star_ids[0]);
        let star = star_template.scheme_ref().target
            .apply_subst(&selected[0].resolved_substitution(&mut engine.ctx)).repr(&mut engine.ctx);
        assert_eq!(star.ty, Type::fun(ty.clone(), ty));
        instances.push(star);
    }
    assert_ne!(instances[0].ty, instances[1].ty);
    assert_eq!(star_template, original_star);
}
