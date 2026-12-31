use std::io::{self, Read};

use phox::repl::repl;
use phox::source::SourceOrigin;
use phox::typesys::Pretty;

fn main() {
    let args: Vec<String> = std::env::args().collect();

    if args.len() == 1 {
        repl();
    } else {
        let (origin, source) = if args[1] == "-" {
            let mut buf = String::new();
            io::stdin().read_to_string(&mut buf).unwrap();
            (SourceOrigin::Stdin, buf)
        } else {
            let source = std::fs::read_to_string(&args[1]).unwrap_or_else(|e| {
                eprintln!("failed to read {}: {}", args[1], e);
                std::process::exit(1);
            });
            (SourceOrigin::File(args[1].clone().into()), source)
        };

        match phox::api::eval_source(origin, source.into()) {
            Ok((val, sch)) => {
                println!("=> {}: {}", val, sch.pretty())
            }
            Err(e) => {
                eprintln!("{}", e);
                drop(e);
                std::process::exit(1);
            }
        }
    }
}
