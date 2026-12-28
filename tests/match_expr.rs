use phox::api::*;

#[test]
fn test_match_bool() {
    let (val, sch) = test_support::eval("match(true) { true => 1 }").unwrap();
    assert_eq!(format!("{}", val), "1");
    assert_eq!(format!("{}", sch.pretty()), "Int");
}

#[test]
fn test_match_tuple() {
    let (val, sch) = test_support::eval("match((1, 2)) { (x, y) => x + y }").unwrap();
    assert_eq!(format!("{}", val), "3");
    assert_eq!(format!("{}", sch.pretty()), "Int");
}

#[test]
fn test_match_option_some() {
    let (val, sch) = test_support::eval("match(Some 1) { Some x => x, None => 0 }").unwrap();
    assert_eq!(format!("{}", val), "1");
    assert_eq!(format!("{}", sch.pretty()), "Int");
}

#[test]
fn test_record_value() {
    let (val, sch) = test_support::eval("@{ x = 1, y = 2 }").unwrap();
    assert_eq!(format!("{}", val), "@{ x = 1, y = 2 }");
    assert_eq!(format!("{}", sch.pretty()), "@{ x: Int, y: Int }");
}

#[test]
fn test_record_match() {
    let (val, sch) = test_support::eval(
        "match(@{ x = 1, y = 2 }) { @{ x = x, y = y } => x + y }"
    ).unwrap();
    assert_eq!(format!("{}", val), "3");
    assert_eq!(format!("{}", sch.pretty()), "Int");
}

#[test]
fn test_record_match_ignore_field() {
    let (val, sch) = test_support::eval(
        "match(@{ x = 10, y = 20 }) { @{ x = x, y = _ } => x }"
    ).unwrap();
    assert_eq!(format!("{}", val), "10");
    assert_eq!(format!("{}", sch.pretty()), "Int");
}

#[test]
fn test_match_scrutinee_scope() {
    for source in [
        "{ let x = 42; match ({ let y = 1; y }) { _ => x } }",
        "{ let x = 7; let z = 42; match ({ let y = 1; y }) { _ => z } }",
        "{ let x = 42; match (match ({ let y = 1; y }) { a => a }) { _ => x } }",
        "{ let x = 42; match ({ let rec f = λn. x; f 0 }) { y => y } }",
        "{ let x = 42; match ({ let rec f = λn. n; 0 }) { _ => x } }",
        "{ let x = 42; match (λy. x) { _ => x } }",
        "{ let x = 42; match (λ(a, b). (a, b, x)) { _ => x } }",
        "{ let x = 42; match ((λa. a) { let y = 1; y }) { _ => x } }",
        "{ let x = 42; match ((@[1])[{ let y = 0; y }]) { _ => x } }",
        "{ let x = 42; match (({ let y = 1; (y, 0) }).0) { _ => x } }",
        "{ let x = 42; match (({ let y = 1; @{a = y} }).a) { _ => x } }",
    ] {
        let (value, _) = test_support::eval(source)
            .unwrap_or_else(|error| panic!("{source}: {error}"));
        assert_eq!(value.to_string(), "42", "{source}");
    }
}

#[test]
fn test_match_arm_scope_after_failed_pattern() {
    let (value, _) = test_support::eval(
        "{ let x = 42;
           match ({ let y = 1; (y, false) }) {
               (a, true) => a,
               (b, _) => x + b
           }
         }"
    ).unwrap();
    assert_eq!(value.to_string(), "43");
}

#[test]
fn test_if_condition_scope() {
    for source in [
        "{ let x = 42; if ({ let y = true; y }) x else 0 }",
        "{ let x = 42; if ({ let y = false; y }) 0 else x }",
    ] {
        let (value, _) = test_support::eval(source)
            .unwrap_or_else(|error| panic!("{source}: {error}"));
        assert_eq!(value.to_string(), "42", "{source}");
    }
}

#[test]
fn test_match_pattern_binding_order() {
    let (value, _) = test_support::eval(
        "{ let x = 42;
           match ({ let y = 0; (Some (1, 2), @{a = 3, b = 4}, @[5, 6, 7]) }) {
               (Some (a, b), @{b = d, a = c}, @[e, tail..]) =>
                   (a, b, c, d, e, tail[0], tail[1], x),
               _ => (0, 0, 0, 0, 0, 0, 0, 0)
           }
         }"
    ).unwrap();
    assert_eq!(value.to_string(), "(1, 2, 3, 4, 5, 6, 7, 42)");
}

#[test]
fn test_lambda_and_letrec_body_scope() {
    let (value, _) = test_support::eval(
        "{ let x = 42;
           let rec f = λ(n, a). if (n == 0) (a, x) else f (n - 1, a);
           (λb. f (1, b)) 3
         }"
    ).unwrap();
    assert_eq!(value.to_string(), "(3, 42)");
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
