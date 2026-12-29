use phox::api::{
    parse_expr, DeclarationNamespace as Ns, OverloadCandidate, OverloadCandidateError,
    StarletCandidates,
};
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
            name_span: (0, 0),
            name: Symbol::Unique(root.concat_str(&["e3_choice"])),
            expr: parse_expr(body).unwrap(),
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

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
