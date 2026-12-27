//! End-to-end structural checks for the standalone C1–C4 pass.
use std::collections::HashMap;

use phox::api::{
    parse_items, DeclarationIndex, DeclarationNamespace as Ns, ImportIndex,
};
use phox::module::{Path, Symbol};
use phox::reference_resolution::{
    lookup, ReferenceLookup, ResolutionError, ResolvedItem, ResolvedItemBody as Body, TypeResolver,
};
use phox::syntax::ast::{Expr, ExprBody, Pat, PatRest, Stmt, TypeAnnotation, Variant};
use phox::typesys::{TraitHead, Type, TypeContext, TypeExpr};

#[derive(Default)]
struct Counts {
    methods: usize,
    starlets: usize,
    annotations: usize,
    records: usize,
    locals: usize,
}

fn symbol(s: &Symbol, declarations: &DeclarationIndex, counts: &mut Counts) {
    match s {
        Symbol::Unresolved(path) => panic!("unresolved {path}"),
        Symbol::Local(_) => counts.locals += 1,
        Symbol::WithCandidates {
            symbol: base,
            declarations: ids,
        } => {
            assert!(!ids.is_empty());
            for id in ids {
                assert!(declarations.get(id).is_some());
            }
            match base.as_ref() {
                Symbol::Method(_) => counts.methods += 1,
                Symbol::Unique(_) => counts.starlets += 1,
                other => panic!("unexpected candidate symbol {other:?}"),
            }
        }
        Symbol::Method(_) | Symbol::Unique(_) => {}
    }
}

fn ty(t: &Type, declarations: &DeclarationIndex, counts: &mut Counts) {
    match t {
        Type::Var(_) => {}
        Type::Con(s) => symbol(s, declarations, counts),
        Type::Proc(args, result) => {
            for arg in args {
                ty(arg, declarations, counts);
            }
            ty(result, declarations, counts);
        }
        Type::Fun(a, b) => {
            ty(a, declarations, counts);
            ty(b, declarations, counts);
        }
        Type::App(a, b) => {
            let TypeExpr::Ty(a) = a.as_ref();
            let TypeExpr::Ty(b) = b.as_ref();
            ty(a, declarations, counts);
            ty(b, declarations, counts);
        }
        Type::Array(t) => ty(t, declarations, counts),
        Type::Tuple(ts) => {
            for t in ts {
                ty(t, declarations, counts);
            }
        }
        Type::Record(fields) => {
            for (_, t) in fields {
                ty(t, declarations, counts);
            }
        }
    }
}

fn head(h: &TraitHead, declarations: &DeclarationIndex, counts: &mut Counts) {
    symbol(&h.name, declarations, counts);
    for t in &h.params {
        ty(t, declarations, counts);
    }
}

fn pattern(p: &Pat, declarations: &DeclarationIndex, counts: &mut Counts) {
    match p {
        Pat::Var(s) => symbol(s, declarations, counts),
        Pat::Con(s, ps) => {
            symbol(s, declarations, counts);
            for p in ps {
                pattern(p, declarations, counts);
            }
        }
        Pat::Tuple(ps) | Pat::Array(ps, _) => {
            for p in ps {
                pattern(p, declarations, counts);
            }
            if let Pat::Array(_, Some(PatRest::Named(s))) = p {
                symbol(s, declarations, counts);
            }
        }
        Pat::Record(fields) => {
            for (_, p) in fields {
                pattern(p, declarations, counts);
            }
        }
        Pat::Wildcard | Pat::Lit(_) => {}
    }
}

fn statement(s: &Stmt, declarations: &DeclarationIndex, counts: &mut Counts) {
    let (Stmt::Let(p, e) | Stmt::LetRec(p, e)) = s;
    pattern(p, declarations, counts);
    expr(e, declarations, counts);
}

fn expr(e: &Expr, declarations: &DeclarationIndex, counts: &mut Counts) {
    match &e.ty_annotated {
        Some(TypeAnnotation::Raw(_)) => panic!("raw annotation"),
        Some(TypeAnnotation::Named(t)) => {
            counts.annotations += 1;
            ty(t, declarations, counts);
        }
        None => {}
    }
    match &e.body {
        ExprBody::Var(s) => symbol(s, declarations, counts),
        ExprBody::Con(s, es) => {
            symbol(s, declarations, counts);
            for e in es {
                expr(e, declarations, counts);
            }
        }
        ExprBody::Abs(p, body) => {
            pattern(p, declarations, counts);
            expr(body, declarations, counts);
        }
        ExprBody::Proc(params, body) => {
            for param in params {
                pattern(param, declarations, counts);
            }
            expr(body, declarations, counts);
        }
        ExprBody::ProcCall(callee, args) => {
            expr(callee, declarations, counts);
            for arg in args {
                expr(arg, declarations, counts);
            }
        }
        ExprBody::App(a, b) | ExprBody::IndexAccess(a, b) => {
            expr(a, declarations, counts);
            expr(b, declarations, counts);
        }
        ExprBody::If(a, b, c) => {
            expr(a, declarations, counts);
            expr(b, declarations, counts);
            expr(c, declarations, counts);
        }
        ExprBody::Match(value, arms) => {
            expr(value, declarations, counts);
            for (p, e) in arms {
                pattern(p, declarations, counts);
                expr(e, declarations, counts);
            }
        }
        ExprBody::Block(items) => {
            for item in items {
                match &item.body {
                    phox::syntax::ast::ItemBody::Stmt(s) => statement(s, declarations, counts),
                    phox::syntax::ast::ItemBody::Expr(e) => expr(e, declarations, counts),
                    _ => panic!("unexpected block declaration"),
                }
            }
        }
        ExprBody::Array(es) | ExprBody::Tuple(es) => {
            for e in es {
                expr(e, declarations, counts);
            }
        }
        ExprBody::Record(fields) => {
            for (_, e) in fields {
                expr(e, declarations, counts);
            }
        }
        ExprBody::FieldAccess(e, _) | ExprBody::TupleAccess(e, _) => expr(e, declarations, counts),
        ExprBody::TraitRecord(h) => {
            counts.records += 1;
            head(h, declarations, counts);
        }
        ExprBody::RawTraitRecord(_) => panic!("raw trait record"),
        ExprBody::Lit(_) | ExprBody::Builtin(_) => {}
    }
}

fn items(items: &[ResolvedItem], declarations: &DeclarationIndex, counts: &mut Counts) {
    for item in items {
        match &item.body {
            Body::Module {
                items: children, ..
            } => self::items(children, declarations, counts),
            Body::Use(_) => {}
            Body::Type(def) => {
                symbol(&def.name, declarations, counts);
                for v in &def.variants {
                    symbol(&v.name(), declarations, counts);
                    if let Variant::Tuple(_, args) = v {
                        for t in args {
                            ty(t, declarations, counts);
                        }
                    }
                }
            }
            Body::Trait(tr) => {
                symbol(&tr.name, declarations, counts);
                for (s, t) in &tr.members {
                    symbol(s, declarations, counts);
                    ty(t, declarations, counts);
                }
            }
            Body::Impl(implementation) => {
                head(&implementation.head, declarations, counts);
                for (s, e) in &implementation.members {
                    symbol(s, declarations, counts);
                    expr(e, declarations, counts);
                }
            }
            Body::Starlet(starlet) => {
                symbol(&starlet.name, declarations, counts);
                expr(&starlet.expr, declarations, counts);
            }
            Body::Stmt(s) => statement(s, declarations, counts),
            Body::Expr(e) => expr(e, declarations, counts),
        }
    }
}

#[test]
fn resolves_complete_module_tree_without_raw_references() {
    let source = r#"
        mod model {
            type Boxed a = Boxed a;
            trait Echo a { echo : a -> a; };
            impl Echo Int { echo = \x. x; };
            *let choose = \x. x + 1;
            *let choose = \x. if (x) false else true;
            let methods = @{ Echo Int };
            let apply = \x. echo x;
        };
        mod facade { use ::__main__::model::Boxed as Container; };
        use facade::Container as Container;
        use model as m;
        let unpack = \Container x. { let y = x; y };
        let annotated = \x. x : Int;
        let result = unpack (Container 42);
        let chosen = m::choose 1;
        (result, chosen)
    "#;
    let mut engine = test_support::engine();
    // Compilation builds the indexes. Only the standalone result is checked.
    engine.run(source).unwrap();
    let root = Path::absolute(vec!["__main__"]);
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(
        engine.declaration_index(),
        engine.import_index(),
        &root,
        &mut context,
    );
    let resolved = resolver
        .resolve_module_tree(&parse_items(source).unwrap(), &HashMap::new())
        .unwrap();
    let mut counts = Counts::default();
    items(&resolved, engine.declaration_index(), &mut counts);
    assert!(counts.methods > 0);
    assert!(counts.starlets > 0);
    assert!(counts.annotations > 0);
    assert!(counts.records > 0);
    assert!(counts.locals > 0);

    let model = root.concat_str(&["model"]);
    let Body::Module {
        items: model_items, ..
    } = &resolved[0].body
    else {
        panic!("model")
    };
    let Body::Stmt(Stmt::Let(_, apply)) = &model_items[6].body else {
        panic!("apply")
    };
    let ExprBody::Abs(_, body) = &apply.body else {
        panic!("lambda")
    };
    let ExprBody::App(method, _) = &body.body else {
        panic!("application")
    };
    let ExprBody::Var(Symbol::WithCandidates {
        declarations: methods,
        ..
    }) = &method.body
    else {
        panic!("method")
    };
    let ReferenceLookup::Declaration(method_id) = lookup(
        engine.declaration_index(),
        engine.import_index(),
        &model,
        "echo",
        Ns::TraitMember,
    ) else {
        panic!("method lookup")
    };
    assert_eq!(methods, &[method_id.clone()]);
    assert_eq!(
        engine.declaration_index().get(&method_id).unwrap().owner,
        Some(Symbol::Unique(model.concat_str(&["Echo"])))
    );

    let Body::Stmt(Stmt::Let(_, chosen)) = &resolved[7].body else {
        panic!("chosen")
    };
    let ExprBody::App(function, _) = &chosen.body else {
        panic!("application")
    };
    let ExprBody::Var(Symbol::WithCandidates {
        declarations: starlets,
        ..
    }) = &function.body
    else {
        panic!("Starlet")
    };
    let ReferenceLookup::Overloads(expected) = lookup(
        engine.declaration_index(),
        engine.import_index(),
        &model,
        "choose",
        Ns::Starlet,
    ) else {
        panic!("overload lookup")
    };
    assert_eq!(starlets, &expected);
    assert_eq!(starlets.len(), 2);

    let ReferenceLookup::Declaration(container) = lookup(
        engine.declaration_index(),
        engine.import_index(),
        &root,
        "Container",
        Ns::ValueConstructor,
    ) else {
        panic!("constructor lookup")
    };
    assert_eq!(
        engine.declaration_index().get(&container).unwrap().symbol,
        Symbol::Unique(model.concat_str(&["Boxed"]))
    );
    let Body::Stmt(Stmt::Let(_, unpack)) = &resolved[4].body else {
        panic!("unpack")
    };
    let ExprBody::Abs(Pat::Con(Symbol::Unique(path), _), _) = &unpack.body else {
        panic!("constructor pattern")
    };
    assert_eq!(*path, model.concat_str(&["Boxed"]));

    // Index construction records the conflict before compilation rejects it.
    let _ = engine.run(
        r#"
        mod left_c5 { let shared = 1; };
        mod right_c5 { let shared = 2; };
        mod collision_c5 {
            use ::__main__::left_c5::*;
            use ::__main__::right_c5::*;
        };
        0
    "#,
    );
    let collision = root.concat_str(&["collision_c5"]);
    let mut resolver = TypeResolver::new(
        engine.declaration_index(),
        engine.import_index(),
        &collision,
        &mut context,
    );
    let error = resolver
        .resolve_module_tree(
            &parse_items("let result = shared;").unwrap(),
            &HashMap::new(),
        )
        .unwrap_err();
    let ResolutionError::Conflict(path, conflict) = error else {
        panic!("expected import conflict")
    };
    assert_eq!(path, Path::relative(vec!["shared"]));
    assert_eq!(conflict.namespace, Some(Ns::Value));
    let mut providers: Vec<_> = conflict
        .providers
        .iter()
        .map(|id| id.module.clone())
        .collect();
    providers.sort();
    assert_eq!(
        providers,
        vec![
            root.concat_str(&["left_c5"]),
            root.concat_str(&["right_c5"])
        ]
    );
}

#[test]
fn reports_unknown_references_in_nested_items() {
    let source = parse_items("let f = \\x. { let y = x; missing };").unwrap();
    let root = Path::absolute(vec!["test"]);
    let declarations = DeclarationIndex::default();
    let imports = ImportIndex::default();
    let mut context = TypeContext::new();
    let mut resolver = TypeResolver::new(&declarations, &imports, &root, &mut context);
    assert_eq!(
        resolver.resolve_module_tree(&source, &HashMap::new()),
        Err(ResolutionError::Unknown(Path::relative(vec!["missing"])))
    );
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
