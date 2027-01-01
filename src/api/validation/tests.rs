use super::*;
use crate::api::{discovery, SourceMap, SubmissionSources};
use crate::typesys::{ApplySubst, RenameForPretty, Repr, Subst, UnifiedContext, VarNameMap};

fn analyze(source: &str) -> Vec<Item> {
    let mut items = crate::api::parse_test::parse(source).unwrap();
    analyze_submission(&mut items, &mut HashMap::new()).unwrap();
    items
}

fn expr(item: &Item) -> &Expr {
    match &item.body {
        ItemBody::Expr(expr) => expr,
        ItemBody::Stmt(Stmt::Let(_, expr) | Stmt::LetRec(_, expr)) => expr,
        _ => panic!("expected an expression or a binding"),
    }
}

#[test]
fn procedure_body_aggregates_effects_from_all_evaluated_children() {
    let items = analyze(
        r"
        *let work! = proc(x, y) {
            let unused = inner!(x, nested!());
            let rec other = inner!(y);
            f (inner!());
            (inner!(), 1);
            @{effect = inner!(), plain = 1};
            @[inner!(), 1];
            Some (inner!());
            if (false) { inner!() } else { 1 };
            match (1) { 0 => inner!(), _ => 1 };
            (inner!()).field;
            (inner!()).0;
            (inner!())[0];
            a[inner!()];
            \z. unused + z
        };
        *let zero! = proc() { 42 };
    ",
    );
    let ItemBody::Decl(Decl::RawStarlet(first)) = &items[0].body else {
        panic!("expected a procedure definition");
    };
    assert_eq!(first.expr.purity, None);
    let ExprBody::Proc(_, body) = &first.expr.body else {
        panic!("expected proc")
    };
    assert_eq!(body.purity, Some(Purity::Impure));
    let ExprBody::Block(children) = &body.body else {
        panic!("expected block")
    };
    let (last, effects) = children.split_last().unwrap();
    for item in effects {
        assert_eq!(expr(item).purity, Some(Purity::Impure), "{item}");
    }
    assert_eq!(expr(last).purity, Some(Purity::Pure));
    let ExprBody::Abs(_, lambda_body) = &expr(last).body else {
        panic!("expected lambda")
    };
    assert_eq!(lambda_body.purity, Some(Purity::Pure));

    let ExprBody::ProcCall(callee, args) = &expr(&children[0]).body else {
        panic!("expected call")
    };
    assert_eq!(callee.purity, None);
    assert_eq!(args[0].purity, Some(Purity::Pure));
    assert_eq!(args[1].purity, Some(Purity::Impure));

    let ItemBody::Decl(Decl::RawStarlet(second)) = &items[1].body else {
        panic!("expected a procedure definition");
    };
    let ExprBody::Proc(_, body) = &second.expr.body else {
        panic!("expected proc")
    };
    assert_eq!(body.purity, Some(Purity::Pure));
}

#[test]
fn structural_constructor_children_and_purity_survive_ast_transforms() {
    let call = Expr::proc_call(Expr::unresolved_var("nested!"), vec![Expr::int(2)]);
    let con = Expr::con(Symbol::unresolved("Some"), vec![call]);
    let mut items = vec![Item::decl(Decl::RawStarlet(RawStarlet {
        name_span: None,
        name: "work!".into(),
        expr: Box::new(Expr::proc(vec![], Expr::block(vec![Item::expr(con)]))),
    }))];
    analyze_submission(&mut items, &mut HashMap::new()).unwrap();
    let ItemBody::Decl(Decl::RawStarlet(starlet)) = &items[0].body else {
        panic!("expected Starlet")
    };
    let ExprBody::Proc(_, body) = &starlet.expr.body else {
        panic!("expected proc")
    };
    let ExprBody::Block(items) = &body.body else {
        panic!("expected block")
    };
    assert_eq!(expr(&items[0]).purity, Some(Purity::Impure));

    for transformed in [
        starlet.expr.as_ref().clone(),
        starlet.expr.repr(&mut UnifiedContext::new()),
        starlet.expr.apply_subst(&Subst::new()),
        starlet.expr.rename_var(&mut VarNameMap::new()),
    ] {
        assert_eq!(transformed, *starlet.expr);
    }
}

#[test]
fn analysis_ignores_purity_claims_for_expressions_and_callees() {
    let mut items = crate::api::parse_test::parse("*let p! = proc() { q!(1) }; 2").unwrap();
    let mut expected = items.clone();
    let ItemBody::Decl(Decl::RawStarlet(starlet)) = &mut items[0].body else {
        panic!("expected Starlet")
    };
    starlet.expr.purity = Some(Purity::Impure);
    let ExprBody::Proc(_, body) = &mut starlet.expr.body else {
        panic!("expected proc")
    };
    let ExprBody::Block(block) = &mut body.body else {
        panic!("expected block")
    };
    let ItemBody::Expr(call) = &mut block[0].body else {
        panic!("expected expression")
    };
    call.purity = Some(Purity::Pure);
    let ExprBody::ProcCall(callee, args) = &mut call.body else {
        panic!("expected call")
    };
    callee.purity = Some(Purity::Pure);
    args[0].purity = Some(Purity::Impure);
    analyze_submission(&mut items, &mut HashMap::new()).unwrap();

    analyze_submission(&mut expected, &mut HashMap::new()).unwrap();
    assert_eq!(items, expected);

    let mut illegal = crate::api::parse_test::parse("q!(1)").unwrap();
    let ItemBody::Expr(expr) = &mut illegal[0].body else {
        panic!("expected call")
    };
    expr.purity = Some(Purity::Pure);
    assert!(matches!(
        analyze_submission(&mut illegal, &mut HashMap::new()),
        Err(Error::InvalidAst(_))
    ));
}

#[test]
fn discovered_copies_are_analyzed_with_fresh_module_context() {
    let root = Path::absolute(vec!["__main__"]);
    let mut items = crate::api::parse_test::parse("mod nested { *let p! = proc() { q!() }; 1 }; 0").unwrap();
    let mut discovered = discovery::discover_module_items(&root, &items, &mut SourceMap::default(), &mut SubmissionSources::default()).unwrap();
    analyze_submission(&mut items, &mut discovered).unwrap();
    let child = &discovered[&root.concat_str(&["nested"])];
    let ItemBody::Decl(Decl::RawStarlet(definition)) = &child[0].body else {
        panic!("expected Starlet")
    };
    let ExprBody::Proc(_, body) = &definition.expr.body else {
        panic!("expected proc")
    };
    assert_eq!(body.purity, Some(Purity::Impure));
    assert_eq!(expr(&child[1]).purity, Some(Purity::Pure));

    let mut items = crate::api::parse_test::parse("*let p! = proc() { q!() }; mod nested { q!() }; 0").unwrap();
    let mut discovered = discovery::discover_module_items(&root, &items, &mut SourceMap::default(), &mut SubmissionSources::default()).unwrap();
    assert!(matches!(
        analyze_submission(&mut items, &mut discovered),
        Err(Error::InvalidAst(_))
    ));
}

#[cfg(feature = "test-fixtures")]
#[test]
fn file_backed_validation_is_atomic_and_compiles_the_analyzed_copy() {
    use crate::api::PhoxEngine;
    use crate::module::{Module, ModuleExt};
    use std::fs;

    struct Fixture(std::path::PathBuf);
    impl Drop for Fixture {
        fn drop(&mut self) {
            let _ = fs::remove_file(self.0.join("child.phx"));
            let _ = fs::remove_dir(&self.0);
        }
    }

    let name = format!("procedure_validation_fixture_{}", std::process::id());
    let dir = std::path::PathBuf::from(&name);
    fs::create_dir(&dir).unwrap();
    let fixture = Fixture(dir);
    let file = fixture.0.join("child.phx");
    fs::write(&file, "let x = 1; q!()").unwrap();

    let mut engine = PhoxEngine::with_boot_fixture();
    engine.run(r"*let stage2_id = \x. x; 0").unwrap();
    engine.run("stage2_id 1").unwrap();
    let cached = engine.specialization_cache_entries();
    assert!(cached > 0);
    let module = Module::new_root(&name);
    engine.roots.add(module.clone());
    let path = module.borrow().path();

    let mut items = crate::api::parse_test::parse_in(&mut engine, "let before_child = 1; mod child; 0").unwrap();
    let error = engine.run_items(&module, &mut items).unwrap_err();
    assert!(
        error.contains("procedure calls are allowed only"),
        "{error}"
    );
    assert!(module.get_submod("child").is_none());
    assert!(engine.declaration_index().declarations_in(&path).is_empty());
    assert!(engine
        .declaration_index()
        .declarations_in(&path.concat_str(&["child"]))
        .is_empty());
    assert_eq!(engine.specialization_cache_entries(), cached);

    fs::write(&file, "*let p! = proc() { 42 }; 1").unwrap();
    engine.run_items(&module, &mut items).unwrap();
    let ItemBody::Decl(Decl::Mod(ModuleDecl { items: Some(child), .. })) = &items[1].body else {
        panic!("expected the adopted file AST");
    };
    assert!(matches!(child[0].body, ItemBody::Decl(Decl::SchStarlet(_))));
    assert_eq!(expr(&child[1]).purity, Some(Purity::Pure));
}
