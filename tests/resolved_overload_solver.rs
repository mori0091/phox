use phox::api::{parse_expr, OverloadCandidate, PhoxEngine, StarletCandidates};
use phox::api::DeclarationNamespace as Ns;
use phox::module::{Path, Symbol};
use phox::syntax::ast::TypedStarlet;
use phox::typesys::{
    solve, solve_with_residual, solve_with_residual_and_selections, Constraint, ConstraintSet,
    FreeVars, OverloadSiteId, Repr, Scheme, SchemeTemplate, Solver, TraitHead, Type, TypeConstraint, Var,
};
use phox::error::Error;

#[test]
fn resolved_candidates_follow_solver_and_keep_identity() {
    let mut engine = PhoxEngine::new();
    engine.run(r#"
        trait SolverFirstE3 a { solver_member_e3 : a -> a; };
        trait SolverSecondE3 a { solver_member_e3 : a -> Bool; };
        impl SolverFirstE3 Int { solver_member_e3 = \x. x; };
        impl SolverSecondE3 Int { solver_member_e3 = \x. true; };
        *let solver_star_e3 = \x. x + 1;
        *let solver_star_e3 = \x. if (x) false else true;
        0
    "#).unwrap();
    let root = Path::absolute(vec!["__main__"]);
    let ids = engine.declaration_index().ids_in_namespace(&root, Ns::TraitMember, "solver_member_e3");
    let candidates = engine.overload_candidates(&ids, &StarletCandidates::default()).unwrap();
    let second = candidates.iter().find(|c| matches!(c,
        OverloadCandidate::TraitMember { owner: Symbol::Unique(path), .. }
            if *path == root.concat_str(&["SolverSecondE3"]))).unwrap();
    let symbol = Symbol::Method("solver_member_e3".into());
    let ty = Type::Var(engine.ctx.ty.fresh_var_id());
    let constraint = OverloadCandidate::resolved_constraint(&engine, OverloadSiteId(1), &symbol, &ty, &candidates).unwrap();
    let (pending, selected) = solve_with_residual_and_selections(&mut engine, vec![constraint]).unwrap();
    assert!(selected.is_empty());
    assert_eq!(pending.len(), 1);
    let mut constraints = pending;
    constraints.push(Constraint::type_eq(&ty, &Type::fun(Type::int(), Type::bool_())));
    let (pending, selected) = solve_with_residual_and_selections(&mut engine, constraints).unwrap();
    assert!(pending.is_empty());
    assert_eq!(selected.len(), 1);
    assert_eq!(selected[0].site, OverloadSiteId(1));
    assert_eq!(&selected[0].declaration, second.id());
    let legacy = engine.impl_env.get_by_member_name(&Symbol::trait_member("solver_member_e3"));
    let legacy_constraint = Constraint::overloaded(
        &Symbol::trait_member("solver_member_e3"),
        &Type::fun(Type::int(), Type::bool_()), &legacy,
    );
    assert!(solve_with_residual(&mut engine, vec![legacy_constraint]).unwrap().is_empty());

    let star_ids = engine.declaration_index().ids_in_namespace(&root, Ns::Starlet, "solver_star_e3");
    let mut starlets = StarletCandidates::default();
    for (id, ty, body) in [
        (&star_ids[0], Type::fun(Type::int(), Type::int()), r"\x. x + 1"),
        (&star_ids[1], Type::fun(Type::bool_(), Type::bool_()), r"\x. if (x) false else true"),
    ] {
        let template = SchemeTemplate::new(Scheme::mono(TypedStarlet {
            name: Symbol::Unique(root.concat_str(&["solver_star_e3"])),
            expr: parse_expr(body).unwrap(),
            ty,
        }));
        starlets.register(&engine, id, template).unwrap();
    }
    let stars = engine.overload_candidates(&star_ids, &starlets).unwrap();
    let star_constraint = OverloadCandidate::resolved_constraint(
        &engine,
        OverloadSiteId(5), &Symbol::Unique(root.concat_str(&["solver_star_e3"])),
        &Type::fun(Type::bool_(), Type::bool_()), &stars,
    ).unwrap();
    let (pending, selected) = solve_with_residual_and_selections(&mut engine, vec![star_constraint]).unwrap();
    assert!(pending.is_empty());
    assert_eq!(selected[0].declaration, star_ids[1]);

    let first = candidates.iter().find(|c| c.id() != second.id()).unwrap();
    let expected = Type::fun(Type::int(), Type::bool_());
    let restricted = OverloadCandidate::resolved_constraint(&engine, OverloadSiteId(2), &symbol, &expected, &[first.clone()]).unwrap();
    assert!(solve_with_residual_and_selections(&mut engine, vec![restricted]).is_err());

    // Equal types must retain both occurrences until the caller can resolve
    // the ambiguity, even when their schemes are identical.
    let same = SchemeTemplate::new(Scheme::mono(Type::int()));
    let ambiguous = Constraint::resolved_overloaded(
        OverloadSiteId(3), &symbol, &Type::int(),
        vec![(first.id().clone(), same.clone()), (second.id().clone(), same)],
    );
    let (pending, selected) = solve_with_residual_and_selections(&mut engine, vec![ambiguous]).unwrap();
    assert!(selected.is_empty());
    assert_eq!(pending.len(), 1);

    // A selected declaration's primary bound is deferred by the normal
    // solver when it mentions a non-touchable variable.
    let var = engine.ctx.ty.fresh_var_id();
    engine.ctx.set_non_touchable(&[Var::Ty(var)].into_iter().collect());
    let scheme = SchemeTemplate::new(Scheme::new(vec![], ConstraintSet {
        primary: Some(Box::new(TraitHead {
            name: Symbol::Unique(root.concat_str(&["UnresolvedE3"])),
            params: vec![Type::Var(var)],
        })),
        requires: Default::default(),
    }, Type::int()));
    let constraint = Constraint::resolved_overloaded(
        OverloadSiteId(4), &symbol, &Type::int(), vec![(first.id().clone(), scheme)],
    );
    let (pending, selected) = solve_with_residual_and_selections(&mut engine, vec![constraint]).unwrap();
    assert_eq!(selected[0].declaration, *first.id());
    assert!(matches!(&pending[..], [Constraint::Ty(TypeConstraint::TraitBound(_))]));

    // With multiple candidates, impl schemes contribute requirements only.
    let bound = |name: &str| TraitHead {
        name: Symbol::Unique(root.concat_str(&[name])),
        params: vec![Type::Var(var)],
    };
    let scheme = SchemeTemplate::new(Scheme::new(vec![], ConstraintSet {
        primary: Some(Box::new(bound("PrimaryE3"))),
        requires: [
            Constraint::trait_bound(&bound("RequiredE3")),
        ].into_iter().collect(),
    }, Type::int()));
    let other = SchemeTemplate::new(Scheme::mono(Type::bool_()));
    let constraint = Constraint::resolved_overloaded(
        OverloadSiteId(6), &symbol, &Type::int(),
        vec![(first.id().clone(), scheme), (second.id().clone(), other)],
    );
    let (pending, selected) = solve_with_residual_and_selections(&mut engine, vec![constraint]).unwrap();
    assert_eq!(selected[0].declaration, *first.id());
    let count = |name: &str| pending.iter().filter(|c| matches!(c,
        Constraint::Ty(TypeConstraint::TraitBound(head))
            if head.name == Symbol::Unique(root.concat_str(&[name])))).count();
    assert_eq!(pending.len(), 1);
    assert_eq!(count("PrimaryE3"), 0);
    assert_eq!(count("RequiredE3"), 1);
    engine.ctx.clear_non_touchable();

    // A selected impl can itself carry requirements. Compare the actual
    // residuals from the legacy and resolved paths for a non-touchable head.
    engine.run(r#"
        trait SolverConstrainedE3 a { solver_constrained_e3 : a -> a -> Bool; };
        trait SolverOtherE3 a { solver_constrained_e3 : a -> a -> Bool; };
        impl SolverConstrainedE3 (Option a) {
            solver_constrained_e3 = \x. \y. @{Eq (Option a)}.(==) x y;
        };
        impl SolverOtherE3 Bool { solver_constrained_e3 = \x. \y. true; };
        0
    "#).unwrap();
    let ids = engine.declaration_index().ids_in_namespace(&root, Ns::TraitMember, "solver_constrained_e3");
    let candidates = engine.overload_candidates(&ids, &StarletCandidates::default()).unwrap();
    let owner = Symbol::Unique(root.concat_str(&["SolverConstrainedE3"]));
    let implementation = engine.impl_env.get_by_name(&owner).pop().unwrap().fresh_copy(&mut engine.ctx);
    let head = implementation.target.head.params[0].clone();
    let mut vars = indexmap::IndexSet::new();
    head.free_vars(&mut engine.ctx, &mut vars);
    assert!(!vars.is_empty());
    engine.ctx.set_non_touchable(&vars);
    let expected = Type::fun(head.clone(), Type::fun(head, Type::bool_()));
    let member = Symbol::trait_member("solver_constrained_e3");
    let legacy = engine.impl_env.get_by_member_name(&member);
    let legacy = Constraint::overloaded(&member, &expected, &legacy);
    let resolved = OverloadCandidate::resolved_constraint(
        &engine, OverloadSiteId(7), &member, &expected, &candidates,
    ).unwrap();
    let old_pending = solve_with_residual(&mut engine, vec![legacy]).unwrap();
    let (new_pending, selected) = solve_with_residual_and_selections(&mut engine, vec![resolved]).unwrap();
    assert_eq!(selected.len(), 1);
    assert!(candidates.iter().any(|c| c.id() == &selected[0].declaration
        && matches!(c, OverloadCandidate::TraitMember { owner: o, .. } if o == &owner)));
    assert!(!old_pending.is_empty());
    let old_pending: Vec<_> = old_pending.iter().map(|c| c.repr(&mut engine.ctx)).collect();
    let new_pending: Vec<_> = new_pending.iter().map(|c| c.repr(&mut engine.ctx)).collect();
    assert_eq!(old_pending, new_pending);
    engine.ctx.clear_non_touchable();

    let ids = [first.id().clone(), second.id().clone(), star_ids[0].clone()];
    let mono = |ty| SchemeTemplate::new(Scheme::mono(ty));
    let arg = Type::Var(engine.ctx.ty.fresh_var_id());
    let result = Type::Var(engine.ctx.ty.fresh_var_id());
    let function = Type::fun(arg.clone(), result.clone());
    let choices = vec![
        (ids[0].clone(), mono(Type::fun(Type::int(), Type::int()))),
        (ids[1].clone(), mono(Type::fun(Type::bool_(), Type::bool_()))),
        (ids[2].clone(), mono(Type::fun(Type::int(), Type::bool_()))),
    ];
    let overload = Constraint::resolved_overloaded(OverloadSiteId(10), &symbol, &function, choices.clone());
    let (pending, selected) = solve_with_residual_and_selections(&mut engine, vec![
        overload, Constraint::type_eq(&arg, &Type::int()),
    ]).unwrap();
    assert!(selected.is_empty());
    assert!(matches!(&pending[..], [Constraint::Ty(TypeConstraint::ResolvedOverloaded(_, _, _, c, _))] if c.len() == 2));
    let mut constraints = pending;
    constraints.push(Constraint::type_eq(&result, &Type::bool_()));
    // Another occurrence of the same name is solved in the same run.
    constraints.push(Constraint::resolved_overloaded(
        OverloadSiteId(11), &symbol, &Type::fun(Type::bool_(), Type::bool_()), choices.clone(),
    ));
    let (pending, selected) = solve_with_residual_and_selections(&mut engine, constraints).unwrap();
    assert!(pending.is_empty());
    assert_eq!(selected.len(), 2);
    assert!(selected.iter().any(|s| s.site == OverloadSiteId(10) && s.declaration == ids[2]));
    assert!(selected.iter().any(|s| s.site == OverloadSiteId(11) && s.declaration == ids[1]));

    let tracked = Constraint::resolved_overloaded(
        OverloadSiteId(12), &symbol, &Type::fun(Type::int(), Type::int()), choices,
    );
    assert!(matches!(solve_with_residual(&mut engine, vec![tracked.clone()]),
        Err(Error::UntrackedOverloadSelection(OverloadSiteId(12)))));
    assert!(matches!(solve(&mut engine, vec![tracked.clone()]),
        Err(Error::UntrackedOverloadSelection(OverloadSiteId(12)))));
    assert!(matches!(Solver::solve(tracked, &mut engine),
        Err(Error::UntrackedOverloadSelection(OverloadSiteId(12)))));
}
