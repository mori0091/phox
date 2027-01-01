use phox::api::{DeclarationNamespace as Ns, OverloadCandidate, OverloadCandidateError, StarletCandidates};
use phox::module::{Path, Symbol};
use phox::reference_resolution::{lookup, ReferenceLookup};
use phox::syntax::ast::TypedStarlet;
use phox::typesys::{Constraint, Scheme, SchemeTemplate, Type};

#[test]
fn candidates_preserve_owner_occurrence_and_typed_starlet_body() {
    let mut engine = test_support::engine();
    engine
        .run(
            r#"
        trait E3First a { e3_shared : a -> a; };
        trait E3Second a { e3_shared : a -> Bool; };
        *let e3_choice = \x. x + 1;
        *let e3_choice = \x. if (x) false else true;
        0
    "#,
        )
        .unwrap();
    let root = Path::absolute(vec!["__main__"]);
    let candidates = |name, namespace| {
        let ReferenceLookup::Overloads(ids) = lookup(
            engine.declaration_index(),
            engine.import_index(),
            &root,
            name,
            namespace,
        ) else {
            panic!("expected overloads")
        };
        ids
    };
    let methods = candidates("e3_shared", Ns::TraitMember);
    let mut starlets = StarletCandidates::default();
    let typed = engine.overload_candidates(&methods, &starlets).unwrap();
    assert_eq!(typed.len(), 2);
    for (candidate, id) in typed.iter().zip(&methods) {
        let OverloadCandidate::TraitMember {
            id: actual,
            owner,
            template,
        } = candidate
        else {
            panic!("expected trait member")
        };
        assert_eq!(actual, id);
        assert_eq!(
            &template
                .scheme_ref()
                .constraints
                .primary
                .as_ref()
                .unwrap()
                .name,
            owner
        );
        assert_eq!(candidate.inference_scheme(), *template);
    }
    let choices = candidates("e3_choice", Ns::Starlet);
    assert_eq!(choices.len(), 2);
    assert!(matches!(
        engine.overload_candidates(&choices, &starlets),
        Err(OverloadCandidateError::MissingStarlet(_))
    ));
    // Associate these source-paired fixtures directly. No lookup by type
    // or symbol is used to recover an occurrence.
    for (id, ty, body) in [
        (
            &choices[0],
            Type::fun(Type::int(), Type::int()),
            r"\x. x + 1",
        ),
        (
            &choices[1],
            Type::fun(Type::bool_(), Type::bool_()),
            r"\x. if (x) false else true",
        ),
    ] {
        let template = SchemeTemplate::new(Scheme::mono(TypedStarlet {
            name_span: None,
            name: Symbol::Unique(root.concat_str(&["e3_choice"])),
            expr: test_support::parse_expr_in(&mut engine, body).unwrap(),
            ty,
        }));
        starlets.register(&engine, id, template.clone()).unwrap();
        assert_eq!(
            starlets.register(&engine, id, template.clone()),
            Err(OverloadCandidateError::DuplicateStarlet(id.clone()))
        );
    }
    let typed = engine.overload_candidates(&choices, &starlets).unwrap();
    let schemes: Vec<_> = typed
        .iter()
        .map(OverloadCandidate::inference_scheme)
        .collect();
    for ((candidate, id), scheme) in typed.iter().zip(&choices).zip(&schemes) {
        let OverloadCandidate::Starlet {
            id: actual,
            template,
        } = candidate
        else {
            panic!("expected Starlet")
        };
        assert_eq!(actual, id);
        assert_eq!(scheme.scheme_ref().target, template.scheme_ref().target.ty);
        assert_eq!(scheme.scheme_ref().vars, template.scheme_ref().vars);
        assert_eq!(
            scheme.scheme_ref().constraints,
            template.scheme_ref().constraints
        );
    }
    let constraint = Constraint::resolved_overloaded(
        phox::typesys::OverloadSiteId(0),
        &Symbol::Unique(root.concat_str(&["e3_choice"])),
        &Type::fun(Type::int(), Type::int()),
        choices.iter().cloned().zip(schemes).collect(),
    );
    let (pending, selected) = phox::typesys::solve_with_residual_and_selections(&mut engine, vec![constraint]).unwrap();
    assert!(pending.is_empty());
    assert_eq!(selected[0].declaration, choices[0]);
}

#[test]
fn candidate_inputs_require_template_sources_in_the_receiving_engine() {
    use phox::api::CandidateApplicationError;
    use phox::error::Error;

    let mut engine = test_support::engine();
    let mut other = test_support::engine();
    let text = r"*let candidate_boundary = \x. (x : Int);";
    for target in [&mut engine, &mut other] {
        target.run(text).unwrap();
    }
    let root = Path::absolute(vec!["__main__"]);
    let symbol = Symbol::Unique(root.concat_str(&["candidate_boundary"]));
    let ids = engine.declaration_index().ids_in_namespace(&root, Ns::Starlet, "candidate_boundary");
    let [id] = ids.as_slice() else { panic!("expected one candidate") };
    let foreign = test_support::parse_expr_in(&mut other, r"\x. (x : Int)").unwrap();
    let foreign_span = foreign.span.unwrap();
    let at = test_support::parse_expr_in(&mut engine, "42").unwrap().span;
    let ty = Type::fun(Type::int(), Type::int());
    let template = SchemeTemplate::new(Scheme::mono(TypedStarlet {
        name_span: at,
        name: symbol,
        expr: foreign,
        ty: ty.clone(),
    }));
    let mut registry = StarletCandidates::default();
    assert_eq!(
        registry.register(&engine, id, template.clone()),
        Err(OverloadCandidateError::InvalidSourceSpan(foreign_span)),
    );
    assert_eq!(
        engine.overload_candidates(&ids, &registry),
        Err(OverloadCandidateError::MissingStarlet(id.clone())),
    );

    let candidate = OverloadCandidate::Starlet { id: id.clone(), template };
    let parents = engine.ctx.ty.parent.clone();
    let bindings = engine.ctx.ty.binding.clone();
    assert_eq!(
        engine.apply_overload_candidates(&[candidate], &ty),
        Err(CandidateApplicationError::Type(Error::InvalidSourceSpan(foreign_span))),
    );
    assert_eq!(engine.ctx.ty.parent, parents);
    assert_eq!(engine.ctx.ty.binding, bindings);

    // A detached registry checked against its original engine can still be
    // passed to another engine, even when the declaration identity matches.
    let own = test_support::parse_expr_in(&mut other, r"\x. x").unwrap();
    let own_span = own.span.unwrap();
    registry.register(&other, id, SchemeTemplate::new(Scheme::mono(TypedStarlet {
        name_span: None,
        name: Symbol::Unique(root.concat_str(&["candidate_boundary"])),
        expr: own,
        ty,
    }))).unwrap();
    assert_eq!(
        engine.overload_candidates(&ids, &registry),
        Err(OverloadCandidateError::InvalidSourceSpan(own_span)),
    );
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
