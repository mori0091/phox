use phox::api::PhoxEngine;

#[test]
fn indexed_records_specialize_one_impl_across_templates() {
    let mut engine = PhoxEngine::new();
    let definitions = r#"
        trait RecordE4d a { rp : a -> Int; rq : a -> Int; };
        impl RecordE4d Int { rp = \x. 1; rq = \x. 2; };
        impl RecordE4d Bool { rp = \x. 3; rq = \x. 4; };
        trait MultiRecordE4d a b { mp : a -> Int; mq : b -> Int; };
        impl MultiRecordE4d Int Bool { mp = \x. 5; mq = \x. 6; };
        impl MultiRecordE4d Bool Int { mp = \x. 7; mq = \x. 8; };
        trait GenericRecordE4d a { gp : a -> Int; };
        impl GenericRecordE4d (Option a) { gp = \x. 10; };
        0
    "#;
    engine.run_with_indexed_resolution(definitions).unwrap();
    let templates = r#"
        *let record_e4d = \x. { let y = (x) : a; @{RecordE4d a} };
        *let nested_e4d = \x. record_e4d x;
        *let generic_record_e4d = \x. {
            let y = (x) : (Option a);
            @{GenericRecordE4d (Option a)}
        };
        trait WrapRecordE4d a { wp : a -> Int; };
        impl WrapRecordE4d (Option a) {
            wp = \x. { let r = @{RecordE4d a}; 9 };
        };
        0
    "#;
    engine.run_with_indexed_resolution(templates).unwrap();
    let source = r#"
        let a = @{MultiRecordE4d Int Bool};
        let b = @{MultiRecordE4d Bool Int};
        let c = nested_e4d 0;
        let d = nested_e4d true;
        let e = @{RecordE4d Int};
        let g = generic_record_e4d (Some 1);
        (a.mp 0, a.mq true, b.mp true, b.mq 0,
         c.rp 0, c.rq 0, d.rp true, d.rq true, e.rp 0, wp (Some 1), g.gp (Some 1))
    "#;
    let (value, ty) = engine.run_with_indexed_resolution(source).unwrap();
    assert_eq!(value.to_string(), "(5, 6, 7, 8, 1, 2, 3, 4, 1, 9, 10)");
    assert_eq!(ty.to_string(), "(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int)");
    let (legacy, legacy_ty) = engine.run_with_legacy_resolution(source).unwrap();
    assert_eq!(value.to_string(), legacy.to_string());
    assert_eq!(ty.to_string(), legacy_ty.to_string());
    let error = engine.run_with_indexed_resolution("@{RecordE4d (Int -> Int)}").unwrap_err();
    assert!(matches!(error, phox::error::Error::MissingImpl(_)), "{error:?}");
    for source in ["record_e4d ()", "nested_e4d ()", "wp (Some ())"] {
        let error = engine.run_with_indexed_resolution(source).unwrap_err();
        assert!(matches!(error, phox::error::Error::MissingImpl(_)), "{source}: {error:?}");
    }
}
