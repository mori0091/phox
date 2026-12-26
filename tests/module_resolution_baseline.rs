#[test]
fn imports_aliases_grouped_names_and_wildcards_across_modules() {
    let mut engine = test_support::engine();
    let (value, _) = engine
        .run(
            r#"
            mod source {
                let left = 10;
                let right = 11;
            };
            mod facade {
                use ::__main__::source::{left as picked, right};
            };
            mod wildcard {
                use ::__main__::source::*;
            };
            use ::__main__::facade::{picked as grouped_left, right as grouped_right};
            use wildcard::*;
            grouped_left + grouped_right + left + right
            "#,
        )
        .unwrap();

    assert_eq!(format!("{value}"), "42");
}

#[test]
fn qualified_absolute_and_module_alias_references_resolve() {
    let mut engine = test_support::engine();
    let (value, _) = engine
        .run(
            r#"
            mod provider { let answer = 42; };
            use provider as p;
            ::__main__::provider::answer + p::answer
            "#,
        )
        .unwrap();

    assert_eq!(format!("{value}"), "84");
}

#[test]
fn starlet_uses_regular_names_and_selects_overloads_by_type() {
    let mut engine = test_support::engine();
    let (value, _) = engine
        .run(
            r#"
            *let choose = \x. x + 1;
            *let choose = \x. if (x) false else true;
            choose 41 + (if (choose false) 1 else 0)
            "#,
        )
        .unwrap();

    assert_eq!(format!("{value}"), "43");
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
