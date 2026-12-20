use std::fs;
use std::path::PathBuf;

use phox::api::PhoxEngine;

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

    let mut engine = PhoxEngine::new();
    let source = format!("mod {module_name}; ::__main__::{module_name}::nested::answer");
    let (value, _) = engine.run(&source).unwrap();

    assert_eq!(format!("{value}"), "42");
}

#[test]
fn discovers_inline_modules_and_preserves_existing_evaluation() {
    let mut engine = PhoxEngine::new();
    let (value, _) = engine
        .run("mod provider { let answer = 40 + 2; }; ::__main__::provider::answer")
        .unwrap();

    assert_eq!(format!("{value}"), "42");
}
