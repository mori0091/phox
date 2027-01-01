use super::*;
use crate::source::{SourceIdExhausted, SourceSpan};
use std::{fmt, path::PathBuf};



#[derive(Debug)]
pub struct SubmissionError {
    kind: SubmissionErrorKind,
    sources: SourceMap,
}

#[derive(Debug, PartialEq)]
pub enum SubmissionErrorKind {
    Register(SourceIdExhausted),
    Parse(LocatedParseError),
    ModuleParse {
        file: PathBuf,
        error: LocatedParseError,
    },
    Compile(Error),
    InvalidSourceSpan(SourceSpan),
}

impl From<Error> for SubmissionErrorKind {
    fn from(error: Error) -> Self {
        match error {
            Error::InvalidSourceSpan(span) => Self::InvalidSourceSpan(span),
            other => Self::Compile(other),
        }
    }
}

impl SubmissionError {
    pub fn kind(&self) -> &SubmissionErrorKind {
        &self.kind
    }

    pub fn source_map(&self) -> &SourceMap {
        &self.sources
    }

    pub fn contains(&self, text: &str) -> bool {
        self.to_string().contains(text)
    }
}

impl fmt::Display for SubmissionError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.kind {
            SubmissionErrorKind::Register(error) => error.fmt(f),
            SubmissionErrorKind::Parse(error) => write!(f, "parse error: {error}"),
            SubmissionErrorKind::ModuleParse { file, error, .. } => {
                write!(f, "parse error `{}` {error}", file.display())
            }
            SubmissionErrorKind::Compile(error) => error.fmt(f),
            SubmissionErrorKind::InvalidSourceSpan(span) => write!(f, "invalid AST source span: {span:?}"),
        }
    }
}

impl std::error::Error for SubmissionError {}

#[derive(Default)]
#[must_use]
pub(crate) struct SubmissionSources {
    registered: Vec<SourceId>,
}

impl SubmissionSources {
    pub(crate) fn parse<T>(
        &mut self,
        map: &mut SourceMap,
        origin: SourceOrigin,
        text: Rc<str>,
        parse: impl FnOnce(&SourceMap, SourceId) -> Result<T, ParseSourceError>,
    ) -> Result<T, SubmissionErrorKind> {
        let id = map
            .register(origin, text)
            .map_err(SubmissionErrorKind::Register)?;
        self.registered.push(id);
        parse(map, id).map_err(|error| match error {
            ParseSourceError::Syntax(error) => SubmissionErrorKind::Parse(error),
            ParseSourceError::UnknownSource(_) => unreachable!("source was just registered"),
        })
    }

    pub(crate) fn discard(self, map: &mut SourceMap) {
        for id in self.registered {
            map.remove(id);
        }
    }

    pub(crate) fn finish<T>(
        self,
        map: &mut SourceMap,
        result: Result<T, SubmissionErrorKind>,
    ) -> Result<T, SubmissionError> {
        result.map_err(|kind| {
            let mut sources = map.take_selected(self.registered);
            if let SubmissionErrorKind::Compile(error) = &kind {
                source_positions::Positions(|span: SourceSpan| {
                    sources.share_selected(map, span.source());
                    Ok(())
                }).error(error).expect("source sharing cannot reject a span");
            }
            SubmissionError { kind, sources }
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn errors_keep_only_their_sources_after_engine_reuse_and_drop() {
        let mut engine = test_engine();
        let fixture_count = engine.sources.entries().count();
        engine.run("let submitted = 7; 0").unwrap();
        let first = engine
            .run_source(SourceOrigin::Stdin, "let first =".into())
            .unwrap_err();
        let SubmissionErrorKind::Parse(located) = first.kind() else { panic!("{first}"); };
        assert!(located.is_unrecognized_eof());
        let id = located.source();
        let second = engine.run("let second =").unwrap_err();
        assert!(first.to_string().starts_with("parse error: "));
        assert_eq!(
            first.source_map().get(id).unwrap().origin(),
            &SourceOrigin::Stdin
        );
        assert_eq!(first.source_map().get(id).unwrap().text(), "let first =");
        assert!(second.source_map().get(id).is_none());
        assert!(engine.sources.get(id).is_none());
        assert_eq!(engine.sources.entries().count(), fixture_count + 1);
        drop(second);
        assert_eq!(engine.run("submitted").unwrap().0.to_string(), "7");
        drop(engine);
        assert_eq!(first.source_map().get(id).unwrap().text(), "let first =");
        drop(first);
        let third = eval("let third =").unwrap_err();
        let SubmissionErrorKind::Parse(located) = third.kind() else {
            panic!("{third}");
        };
        let source = located.source();
        assert_ne!(source, id);
        assert_eq!(
            third.source_map().get(source).unwrap().text(),
            "let third ="
        );
    }

    #[test]
    fn api_keeps_successful_file_and_inline_input_once_without_inventing_ast_sources() {
        let mut engine = test_engine();
        let before = engine.sources.entries().count();
        let path = SourceOrigin::File("api-input.phx".into());
        let text = "mod submission_inline { let x = 1; }; 0";
        engine.run_source(path.clone(), text.into()).unwrap();
        let matches: Vec<_> = engine
            .sources
            .entries()
            .filter(|(_, s)| s.origin() == &path)
            .collect();
        assert_eq!(matches.len(), 1);
        assert_eq!(matches[0].1.text(), text);
        assert_eq!(engine.sources.entries().count(), before + 1);

        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let mut items = vec![Item::expr(Expr::int(1))];
        engine.run_items(&root, &mut items).unwrap();
        assert_eq!(engine.sources.entries().count(), before + 1);
        engine.run_source(path, "1".into()).unwrap();
        assert_eq!(engine.sources.entries().count(), before + 2);
    }

    #[test]
    fn external_sources_follow_the_outer_submission_through_discovery_errors() {
        struct Directory(std::path::PathBuf);
        impl Drop for Directory {
            fn drop(&mut self) {
                std::fs::remove_dir_all(&self.0).unwrap();
            }
        }
        let name = format!("submission_sources_{}", std::process::id());
        let dir = Directory(std::path::PathBuf::from(&name));
        std::fs::create_dir(&dir.0).unwrap();
        let outer = dir.0.join("outer.phx");
        std::fs::write(&outer, "mod missing; 0").unwrap();
        let mut engine = test_engine();
        let root = Module::new_root(&name);
        engine.roots.add(root.clone());
        let before = engine.sources.entries().count();
        let missing = engine.run_mod(&root, "mod outer; 0").unwrap_err();
        assert!(missing.contains("module not found"));
        assert_eq!(missing.source_map().entries().count(), 2);
        assert!(missing
            .source_map()
            .entries()
            .any(|(_, s)| s.text() == "mod missing; 0"));
        assert_eq!(engine.sources.entries().count(), before);
        std::fs::write(&outer, "let inner =").unwrap();
        let parse = engine.run_mod(&root, "mod outer; 0").unwrap_err();
        let SubmissionErrorKind::ModuleParse { error, file } = parse.kind() else {
            panic!("{parse}");
        };
        let source = error.source();
        assert!(file.ends_with(&outer));
        assert_eq!(
            parse.source_map().get(source).unwrap().text(),
            "let inner ="
        );
        assert!(parse.to_string().starts_with("parse error `"));
        assert!(root.get_submod("outer").is_none());
        assert_eq!(engine.sources.entries().count(), before);
        std::fs::write(&outer, "let inner = 7; 0").unwrap();
        engine.run_mod(&root, "mod outer; 0").unwrap();
        assert_eq!(engine.sources.entries().count(), before + 2);
        assert!(engine
            .sources
            .entries()
            .any(|(id, s)| id != source && s.text() == "let inner = 7; 0"));
    }

    #[test]
    fn compile_and_evaluation_errors_transfer_sources_after_rollback() {
        let mut engine = test_engine();
        let root = engine.roots.get(DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        engine.run("mod occupied { 0 }; 0").unwrap();
        let before = engine.sources.entries().count();
        let globals = engine.globals.clone();
        for (source, message) in [
            ("mod occupied { 0 }; 0", "duplicate module"),
            ("let failed_value = if (1) 2 else 3; 0", "type"),
            (
                "mod failed_child { let child_value = 2; }; let failed_value = 7; 1 / 0",
                "runtime error: division by zero",
            ),
        ] {
            let error = engine.run(source).unwrap_err();
            assert!(
                matches!(error.kind(), SubmissionErrorKind::Compile(_)),
                "{error}"
            );
            assert!(error.contains(message), "{error}");
            assert_eq!(error.source_map().entries().count(), 1);
            assert_eq!(
                error.source_map().entries().next().unwrap().1.text(),
                source
            );
            assert_eq!(engine.sources.entries().count(), before);
            assert_eq!(engine.globals, globals);
            assert!(root.get_submod("failed_child").is_none());
        }
        assert_eq!(
            engine
                .run("let failed_value = 18; failed_value")
                .unwrap()
                .0
                .to_string(),
            "18"
        );
    }

    #[cfg(feature = "test-fixtures")]
    #[test]
    fn boot_fixture_preserves_real_boot_source_ids_and_origins() {
        let first = PhoxEngine::with_boot_fixture();
        let mut second = PhoxEngine::with_boot_fixture();
        let mut saw_file = false;
        let mut saw_imports = false;
        let mut saw_signature = false;
        for (id, snapshot) in first.sources.entries() {
            let copy = second.sources.get(id).unwrap();
            assert_eq!(
                (snapshot.origin(), snapshot.text()),
                (copy.origin(), copy.text())
            );
            match snapshot.origin() {
                SourceOrigin::File(path) => saw_file |= path.ends_with("core.phx"),
                SourceOrigin::Builtin {
                    name: "user-root imports",
                } => saw_imports = true,
                SourceOrigin::Builtin { .. } => saw_signature = true,
                _ => panic!("unexpected boot source"),
            }
        }
        assert!(saw_file && saw_imports && saw_signature);
        second.run("0").unwrap();
        assert_eq!(
            second.sources.entries().count(),
            first.sources.entries().count() + 1
        );
    }
}
