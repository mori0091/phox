use std::fs;
use std::path::PathBuf;

use phox::module::{Module, ModuleExt, Path, RootModules};

struct FixtureFile {
    path: PathBuf,
    created_dir: Option<PathBuf>,
}

impl Drop for FixtureFile {
    fn drop(&mut self) {
        let _ = fs::remove_file(&self.path);
        if let Some(dir) = &self.created_dir {
            let _ = fs::remove_dir(dir);
        }
    }
}

#[test]
fn discovers_file_module_and_nested_inline_module_before_running() {
    let module_name = format!("stage1_fixture_{}", std::process::id());
    let module_dir = std::env::current_dir().unwrap().join("__main__");
    let created_dir = if module_dir.exists() {
        None
    } else {
        fs::create_dir(&module_dir).unwrap();
        Some(module_dir.clone())
    };
    let fixture_path = module_dir.join(format!("{module_name}.phx"));
    let _fixture = FixtureFile {
        path: fixture_path.clone(),
        created_dir,
    };
    fs::write(
        &fixture_path,
        "mod nested { let answer = 42; }; let value = 1;",
    )
    .unwrap();

    let mut engine = test_support::engine();
    let source = format!("mod {module_name}; ::__main__::{module_name}::nested::answer");
    let (value, _) = engine.run(&source).unwrap();

    assert_eq!(format!("{value}"), "42");
}

#[test]
fn discovers_inline_modules_and_preserves_existing_evaluation() {
    let mut engine = test_support::engine();
    let (value, _) = engine
        .run("mod provider { let answer = 40 + 2; }; ::__main__::provider::answer")
        .unwrap();

    assert_eq!(format!("{value}"), "42");
}

#[test]
fn root_modules_lists_every_current_module_tree_path() {
    let core = Module::new_root("core");
    let cmp = core.add_submod("cmp");
    cmp.add_submod("ordering");
    core.add_submod("fmt");

    let prelude = Module::new_root("prelude");
    prelude.add_submod("iter");

    let mut roots = RootModules::new();
    roots.add(core.clone());
    roots.add(prelude);

    let mut paths = roots.module_paths();
    paths.sort();
    assert_eq!(
        paths,
        vec![
            Path::absolute(vec!["core"]),
            Path::absolute(vec!["core", "cmp"]),
            Path::absolute(vec!["core", "cmp", "ordering"]),
            Path::absolute(vec!["core", "fmt"]),
            Path::absolute(vec!["prelude"]),
            Path::absolute(vec!["prelude", "iter"]),
        ]
    );
    assert_eq!(core.submods().len(), 2);
}

mod test_support {
    #![allow(dead_code)]
    include!(concat!(env!("CARGO_MANIFEST_DIR"), "/tests-support/test_helpers.rs"));
}
