use phox::api::{CandidateApplicationError, DeclarationNamespace, OverloadCandidate, PhoxEngine, StarletCandidates};
use phox::module::{Path, Symbol};
use phox::syntax::ast::{Expr, ExprBody, Lit};
use phox::typesys::{
    solve_with_residual_and_selections, OverloadSiteId, Repr, Type,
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
        assert_eq!(heads, vec![expected_head]);
        let constraint = OverloadCandidate::resolved_constraint(
            &engine, OverloadSiteId(30), &symbol, &expected, &candidates,
        ).unwrap();
        let (pending, selections) = solve_with_residual_and_selections(&mut engine, vec![constraint]).unwrap();
        assert!(pending.is_empty());
        assert_eq!(selections[0].declaration, ids[0]);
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
}
