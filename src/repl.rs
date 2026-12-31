use crate::api::{self, Submission, SubmissionErrorKind, SubmissionSources};
use crate::source::SourceOrigin;
use crate::typesys::*;

use lalrpop_util::ParseError;
use std::io;

struct PendingInput {
    submission: u64,
    expression: bool,
    sources: SubmissionSources,
}

pub fn repl() {
    let mut phox = api::PhoxEngine::new();
    repl_loop(&mut phox, |line| io::stdin().read_line(line));
}

fn repl_loop(
    phox: &mut api::PhoxEngine,
    mut read_line: impl FnMut(&mut String) -> io::Result<usize>,
) {
    let mut buffer = String::new();
    let mut pending: Option<PendingInput> = None;
    let mut last_submission = 0u64;

    loop {
        print!("{}", if pending.is_some() { "| " } else { "> " });
        io::Write::flush(&mut io::stdout()).unwrap();

        let mut line = String::new();
        let read = read_line(&mut line);
        if !matches!(read, Ok(size) if size > 0) {
            if let Some(input) = pending.take() {
                input.sources.discard(&mut phox.sources);
            }
            read.unwrap();
            println!();
            break;
        }
        buffer.push_str(&line);

        let mut file = None;
        let mut attempt = match pending.take() {
            Some(attempt) => attempt,
            None => {
                let expression = if let Some(source) = run_source(&buffer) {
                    if source.is_empty() {
                        println!("Required an expression: :run <expr>\n");
                        buffer.clear();
                        continue;
                    }
                    true
                } else {
                    if buffer.starts_with(':') && !buffer.starts_with("::") {
                        match handle_command(phox, &buffer) {
                            CommandResult::Exit => {
                                println!();
                                std::process::exit(0);
                            }
                            CommandResult::Continue => {
                                buffer.clear();
                                println!();
                                continue;
                            }
                            CommandResult::Load(path, src) => {
                                file = Some(path);
                                buffer = src;
                            }
                        }
                    }
                    false
                };
                last_submission = last_submission
                    .checked_add(1)
                    .expect("REPL submission numbers exhausted");
                PendingInput {
                    submission: last_submission,
                    expression,
                    sources: SubmissionSources::default(),
                }
            }
        };
        let origin = file.map_or(
            SourceOrigin::Repl {
                submission: attempt.submission,
            },
            SourceOrigin::File,
        );
        let module = phox.roots.get(api::DEFAULT_USER_ROOT_MODULE_NAME).unwrap();
        let result = if attempt.expression {
            attempt
                .sources
                .parse(
                    &mut phox.sources,
                    origin,
                    run_source(&buffer).unwrap().into(),
                    api::parse_expression,
                )
                .map(ParsedInput::Expression)
        } else {
            attempt
                .sources
                .parse(
                    &mut phox.sources,
                    origin,
                    buffer.as_str().into(),
                    api::parse,
                )
                .map(ParsedInput::Items)
        };
        let outcome = match result {
            Ok(ParsedInput::Expression(expr)) => {
                phox.finish_submission(&module, Submission::Host(expr), attempt.sources)
            }
            Ok(ParsedInput::Items(mut items)) => {
                phox.finish_submission(&module, Submission::Module(&mut items), attempt.sources)
            }
            Err(SubmissionErrorKind::Parse {
                error: ParseError::UnrecognizedEof { .. },
                ..
            }) => {
                pending = Some(attempt);
                continue;
            }
            Err(kind) => attempt.sources.finish(&mut phox.sources, Err(kind)),
        };
        match outcome {
            Err(error) => println!("{error}"),
            Ok((val, sch)) => println!("=> {}: {}", val, sch.pretty()),
        }
        println!();
        buffer.clear();
    }
}

enum ParsedInput {
    Expression(crate::syntax::ast::Expr),
    Items(crate::syntax::ast::Program),
}

fn run_source(input: &str) -> Option<&str> {
    input
        .strip_prefix(":run")
        .filter(|source| source.is_empty() || source.starts_with(char::is_whitespace))
        .map(str::trim_start)
}

enum CommandResult {
    Continue,
    Exit,
    Load(std::path::PathBuf, String),
}

fn help() {
    println!(
        r#"
:quit, :q
    exit REPL.

:help, :h, or :?
    print this help messages.

:load <path>, :l <path>
    load and evaluate Phox source file specified by <path>.

:run <expr>
    evaluate a Phox expression in a procedure body.

:modules, :m
    print list of root modules.

:using, :u
    print list of using aliases for each modules.

:symbols, :s
    print list of symbols for each modules.

:impls, or :impls [options]
    print list of `impl`s.
    options:
        -v, or --verbose
            print also the `impl`s' implementation.
"#
    );
}

fn handle_command(phox: &mut api::PhoxEngine, input: &str) -> CommandResult {
    let tokens: Vec<&str> = input.trim_start_matches(':').split_whitespace().collect();
    match tokens.as_slice() {
        ["quit"] | ["q"] => CommandResult::Exit,

        ["help"] | ["h"] | ["?"] => {
            help();
            CommandResult::Continue
        }

        ["load"] | ["l"] => {
            println!("Required an argument: {}", input);
            CommandResult::Continue
        }
        ["load", path] | ["l", path] => match std::fs::read_to_string(path) {
            Ok(src) => CommandResult::Load(path.into(), src),
            Err(e) => {
                println!("failed to read {}: {}", path, e);
                CommandResult::Continue
            }
        },

        ["modules"] | ["m"] => {
            for name in phox.roots.keys() {
                println!("{}", name);
            }
            CommandResult::Continue
        }
        ["using"] | ["u"] => {
            use crate::module::Symbol;
            for module in phox.roots.values() {
                println!("mod {};", module.borrow().path().pretty());
                let mut aliases = module
                    .borrow()
                    .using
                    .clone()
                    .into_iter()
                    .collect::<Vec<_>>();
                aliases.sort_by_key(|(_alias, path)| path.pretty());
                for (alias, path) in aliases.iter() {
                    let tmp = Symbol::Local(alias.to_string());
                    println!("  use {:<30} as {}", path.pretty(), tmp.pretty());
                }
                println!();
            }
            CommandResult::Continue
        }
        ["symbols"] | ["s"] => {
            let mut mods = phox.module_symbol_envs.iter().collect::<Vec<_>>();
            mods.sort_by_key(|(path, _)| path.pretty());
            for (path, symbol_env) in mods.iter() {
                println!("mod {};", path.pretty());
                let map = symbol_env.clone_map();
                let mut syms = map.iter().collect::<Vec<_>>();
                syms.sort_by_key(|(path, _)| path.pretty());
                for (path, symbol) in syms.iter() {
                    println!("  {:<30} {:?}", path.pretty(), symbol);
                }
                println!();
            }
            CommandResult::Continue
        }

        ["impls"] => {
            let mut tmpls = phox.impl_env.iter().collect::<Vec<_>>();
            tmpls.sort_by(|a, b| {
                a.scheme_ref()
                    .target
                    .head
                    .head
                    .partial_cmp(&b.scheme_ref().target.head.head)
                    .unwrap()
            });
            for tmpl in tmpls {
                let sch = tmpl.scheme_ref();
                println!("{}", sch.pretty());
            }

            let mut tmpls = phox.starlet_env.iter().collect::<Vec<_>>();
            tmpls.sort_by(|a, b| {
                a.scheme_ref()
                    .target
                    .name
                    .partial_cmp(&b.scheme_ref().target.name)
                    .unwrap()
            });
            for tmpl in tmpls {
                let sch = tmpl.scheme_ref();
                println!("{}", sch.pretty());
            }

            CommandResult::Continue
        }
        ["impls", "--verbose"] | ["impls", "-v"] => {
            let mut tmpls = phox.impl_env.iter().collect::<Vec<_>>();
            tmpls.sort_by(|a, b| {
                a.scheme_ref()
                    .target
                    .head
                    .head
                    .partial_cmp(&b.scheme_ref().target.head.head)
                    .unwrap()
            });
            for tmpl in tmpls {
                let sch = tmpl.scheme_ref();
                println!("{};", sch.prettry_all());
                println!();
            }

            let mut tmpls = phox.starlet_env.iter().collect::<Vec<_>>();
            tmpls.sort_by(|a, b| {
                a.scheme_ref()
                    .target
                    .name
                    .partial_cmp(&b.scheme_ref().target.name)
                    .unwrap()
            });
            for tmpl in tmpls {
                let sch = tmpl.scheme_ref();
                println!("{};", sch.pretty_all());
                println!();
            }

            CommandResult::Continue
        }
        ["impls", _unknown] => {
            println!("Unknown option: {}", input);
            CommandResult::Continue
        }

        _ => {
            println!("Unknown command: {}", input);
            CommandResult::Continue
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::BufRead;

    #[test]
    fn continuation_keeps_successful_attempts_and_discards_failures_and_eof() {
        let mut engine = api::test_engine();
        let before = engine.sources.entries().count();
        let mut input = io::Cursor::new("1\n(2 +\n3)\n:run (4 +\n5)\n(6 +\n)\n(7 +\n");
        repl_loop(&mut engine, |line| input.read_line(line));
        let mut attempts: Vec<_> = engine
            .sources
            .entries()
            .filter_map(|(id, s)| match s.origin() {
                SourceOrigin::Repl { submission } => Some((*submission, s.text(), id)),
                _ => None,
            })
            .collect();
        attempts.sort_by_key(|&(submission, text, _)| (submission, text.len()));
        assert_eq!(
            attempts
                .iter()
                .map(|&(number, text, _)| (number, text))
                .collect::<Vec<_>>(),
            [
                (1, "1\n"),
                (2, "(2 +\n"),
                (2, "(2 +\n3)\n"),
                (3, "(4 +\n"),
                (3, "(4 +\n5)\n")
            ],
        );
        assert_ne!(attempts[1].2, attempts[2].2);
        assert_eq!(engine.sources.entries().count(), before + 5);
    }

    #[test]
    fn load_uses_file_origin_for_the_first_attempt_and_repl_for_continuation() {
        let mut engine = api::test_engine();
        let path =
            std::env::temp_dir().join(format!("phox-repl-continuation-{}.phx", std::process::id()));
        std::fs::write(&path, "(1 +\n").unwrap();
        let mut input = io::Cursor::new(format!(":load {}\n2)\n", path.display()));
        repl_loop(&mut engine, |line| input.read_line(line));
        std::fs::remove_file(&path).unwrap();
        assert!(engine
            .sources
            .entries()
            .any(|(_, s)| s.origin() == &SourceOrigin::File(path.clone()) && s.text() == "(1 +\n"));
        assert!(engine.sources.entries().any(|(_, s)| s.origin()
            == &(SourceOrigin::Repl { submission: 1 })
            && s.text() == "(1 +\n2)\n"));
    }

    #[test]
    fn interrupted_read_discards_pending_sources_before_propagating_failure() {
        let mut engine = api::test_engine();
        let before = engine.sources.entries().count();
        let mut first = true;
        let failed = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
            repl_loop(&mut engine, |line| {
                if std::mem::take(&mut first) {
                    line.push_str("(1 +\n");
                    Ok(line.len())
                } else {
                    Err(io::Error::from(io::ErrorKind::Interrupted))
                }
            });
        }));
        assert!(failed.is_err());
        assert_eq!(engine.sources.entries().count(), before);
    }
}
