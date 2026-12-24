extern crate steel;
extern crate steel_derive;
extern crate steel_repl;

mod cli;
mod debugger;
mod heap;

pub use cli::{CliExit, SteelCliArgs};
use cli::{DocArgs, OutputType, SteelSubcommand};
use steel::steel_vm::engine::Engine;
use steel_doc::walk_dir;
use steel_repl::{register_readline_module, run_repl};

use std::env::current_dir;
use std::path::{Path, PathBuf};
use std::process;
use std::{error::Error, fs};

const DOC_OUTPUT_DIR: &str = "docs";

impl DocArgs {
    fn process(self, vm: &mut Engine) -> Result<(), Box<dyn Error + 'static>> {
        let docs_with_defaults =
            self.with_defaults(current_dir()?, Path::new(DOC_OUTPUT_DIR).to_path_buf());
        let mut writer = std::io::BufWriter::new(std::io::stdout());
        walk_dir(&mut writer, docs_with_defaults.input_path.unwrap(), vm)?;
        Ok(())
    }

    fn with_defaults(mut self, default_input_path: PathBuf, default_output_path: PathBuf) -> Self {
        self.input_path = self.input_path.or(Some(default_input_path));
        self.output_path = self.output_path.or(Some(default_output_path));
        self.output_type = self.output_type.or(Some(OutputType::Markdown));
        self
    }
}

#[cfg(feature = "build-info")]
const VERSION_MESSAGE: &str = concat!(
    env!("CARGO_PKG_VERSION"),
    "-",
    env!("VERGEN_RUSTC_SEMVER"),
    " (",
    env!("VERGEN_BUILD_DATE"),
    ")"
);

pub fn run(clap_args: SteelCliArgs) -> Result<(), Box<dyn Error>> {
    let mut vm = Engine::new();
    vm.register_value("std::env::args", steel::SteelVal::ListV(vec![].into()));

    register_readline_module(&mut vm);

    match clap_args {
        SteelCliArgs {
            default_file: None,
            action: None,
            ..
        } => {
            // if arguments.iter().find(|x| x.as_str() == "--help").is_some() {
            //     println!("{}", Args::command().render_long_help());
            // }

            #[cfg(feature = "build-info")]
            {
                println!("{}", VERSION_MESSAGE);
            }
            run_repl(vm)?;
            Ok(())
        }

        SteelCliArgs {
            default_file: None,
            action:
                Some(SteelSubcommand::Debug {
                    file,
                    all,
                    breaks,
                    first,
                    arguments,
                }),
            ..
        } => {
            vm.register_value(
                "std::env::args",
                steel::SteelVal::ListV(
                    arguments
                        .into_iter()
                        .map(|x| steel::SteelVal::StringV(x.into()))
                        .collect(),
                ),
            );
            let stops = if all {
                steel::steel_vm::debugger::ErrorStops::All
            } else {
                steel::steel_vm::debugger::ErrorStops::Uncaught
            };
            let start = if first {
                debugger::Start::AtFirstLine
            } else {
                debugger::Start::Running
            };
            debugger::run(vm, file, stops, breaks, start)
        }

        SteelCliArgs {
            default_file: None,
            action:
                Some(SteelSubcommand::Heap {
                    file,
                    rate,
                    out,
                    arguments,
                }),
            ..
        } => {
            vm.register_value(
                "std::env::args",
                steel::SteelVal::ListV(
                    arguments
                        .into_iter()
                        .map(|x| steel::SteelVal::StringV(x.into()))
                        .collect(),
                ),
            );
            heap::run(vm, file, rate, out)
        }

        SteelCliArgs {
            default_file: Some(path),
            action: None,
            arguments,
        } => {
            vm.register_value(
                "std::env::args",
                steel::SteelVal::ListV(
                    arguments
                        .into_iter()
                        .map(|x| steel::SteelVal::StringV(x.into()))
                        .collect(),
                ),
            );

            #[cfg(target_family = "unix")]
            let path = path.to_str().unwrap();

            #[cfg(target_family = "windows")]
            let path = path.display().to_string().replace("\\", "/");

            let res = vm.compile_and_run_raw_program(format!("(require \"{}\")", path));

            if let Err(e) = res {
                vm.raise_error(e.clone());
                process::exit(1);
            }

            Ok(())
        }

        SteelCliArgs {
            default_file: None,
            action: Some(SteelSubcommand::Test { default_file }),
            ..
        } => {
            let file_or_current_dir: String = default_file.unwrap_or(".".to_string());
            if let Some(path) = PathBuf::from(file_or_current_dir).to_str() {
                let mut vm = Engine::new();
                vm.register_value(
                    "std::env::args",
                    steel::SteelVal::ListV(vec![path.to_string().into()].into()),
                );
                let test_script = include_str!("../cogs/test-runner.scm");
                if let Err(e) = vm.run(test_script) {
                    vm.raise_error(e.clone());
                    return Err(Box::new(e));
                }
            }
            Ok(())
        }
        SteelCliArgs {
            default_file: None,
            action: Some(SteelSubcommand::Doc(doc_args)),
            ..
        } => doc_args.process(&mut vm),

        SteelCliArgs {
            default_file: None,
            action:
                Some(SteelSubcommand::Bytecode {
                    default_file: Some(path),
                }),
            ..
        } => {
            #[cfg(target_family = "unix")]
            let path = path.to_str().unwrap().to_string();

            #[cfg(target_family = "windows")]
            let path = path.display().to_string().replace("\\", "/");

            let program = vm.emit_raw_program_no_path(format!("(require \"{}\")", path));

            match program {
                Ok(program) => {
                    vm.debug_print_build(path, program).unwrap();
                }
                Err(e) => vm.raise_error(e),
            }

            Ok(())
        }

        SteelCliArgs {
            default_file: None,
            action:
                Some(SteelSubcommand::Ast {
                    default_file: Some(path),
                    expanded,
                    pretty,
                    require,
                }),
            ..
        } => {
            let contents = fs::read_to_string(path.clone())?;

            let expanded = expanded.unwrap_or(true);
            let pretty = pretty.unwrap_or(true);
            let require = require.unwrap_or(false);

            let res = match (expanded, pretty) {
                (true, true) => {
                    let original_path = path.clone();

                    #[cfg(target_family = "unix")]
                    let path = path.to_str().unwrap().to_string();

                    #[cfg(target_family = "windows")]
                    let path = path.display().to_string().replace("\\", "/");

                    if require {
                        vm.emit_fully_expanded_ast_to_string(
                            &format!("(require \"{}\")", path),
                            None,
                        )
                    } else {
                        vm.emit_fully_expanded_ast_to_string(&contents, Some(original_path.clone()))
                    }
                }
                (true, false) => vm
                    .emit_fully_expanded_ast(&contents, Some(path.clone()))
                    .map(|ast| format!("{:#?}", ast)),
                (false, true) => Engine::emit_ast_to_string(&contents),
                (false, false) => Engine::emit_ast(&contents).map(|ast| format!("{:#?}", ast)),
            };

            match res {
                Ok(ast) => println!("{ast}"),
                Err(e) => vm.raise_error(e),
            }

            Ok(())
        }

        SteelCliArgs {
            default_file: None,
            action:
                Some(SteelSubcommand::Interactive {
                    default_file: Some(path),
                    arguments: _,
                }),
            ..
        } => {
            let contents =
                fs::read_to_string(&path).expect("Something went wrong reading the file");
            let res = vm.compile_and_run_raw_program_with_path(contents.clone(), path.clone());

            if let Err(e) = res {
                vm.raise_error(e);
            }

            run_repl(vm)?;
            Ok(())
        }

        SteelCliArgs {
            default_file: None,
            action: Some(SteelSubcommand::Compile { file }),
            ..
        } => {
            println!("---- Warning: This is an experimental feature ----");

            let entrypoint =
                fs::read_to_string(&file).expect("Something went wrong reading the file");

            // Something went wrong - TODO: Raise the error correctly
            let non_interactive_program =
                Engine::create_non_interactive_program_image(entrypoint, file).unwrap();

            let mut temporary_output = PathBuf::from("steel_target/src");

            if !temporary_output.exists() {
                std::fs::create_dir_all(&temporary_output).unwrap();
            } else {
                // Clean up I guess?
                std::fs::remove_dir_all(&temporary_output).unwrap();
                std::fs::create_dir_all(&temporary_output).unwrap();
            }

            temporary_output.push("program.bin");

            // This probably needs to get stashed in some temporary target directory?
            non_interactive_program.write_bytes_to_file(&temporary_output);

            temporary_output.pop();

            let rust_entrypoint = r#"
fn main() {
    steel::steel_vm::engine::Engine::execute_non_interactive_program_image(include_bytes!("program.bin"));
}
            "#;

            temporary_output.push("main.rs");

            std::fs::write(&temporary_output, rust_entrypoint).unwrap();

            temporary_output.pop();
            temporary_output.pop();

            temporary_output.push("Cargo.toml");

            let toml_file = r#"
[package]
name = "steel-executable"
authors = [""]
edition = "2021"
license = "MIT OR Apache-2.0"
version = "0.1.0"

[workspace]


[dependencies]
# steel-core = { git = "https://github.com/mattwparas/steel.git", features = ["dylibs", "stacker", "sync"] }
steel-core = { path = "../crates/steel-core", features = ["dylibs", "stacker", "sync"] }

[profile.release]
debug = false
lto = true
            "#;
            std::fs::write(&temporary_output, toml_file).unwrap();
            std::process::Command::new("cargo")
                .current_dir("steel_target")
                .arg("build")
                .arg("--release")
                .spawn()
                .unwrap()
                .wait()
                .unwrap();

            Ok(())
        }

        SteelCliArgs {
            default_file: None,
            action: Some(SteelSubcommand::Dylib),
            ..
        } => {
            #[cfg(not(target_os = "redox"))]
            cargo_steel_lib::run(Vec::new(), Vec::new())?;

            #[cfg(target_os = "redox")]
            println!("Creating dylibs is not yet supported on Redox");

            Ok(())
        }

        SteelCliArgs {
            default_file: None,
            action: Some(SteelSubcommand::Keys),
            ..
        } => {
            if let Err(e) = steel_repl::run_keys(&mut vm) {
                vm.raise_error(e.clone());
                process::exit(1);
            }
            Ok(())
        }

        SteelCliArgs {
            default_file: None,
            action: Some(SteelSubcommand::Completions { shell }),
            ..
        } => {
            print!("{}", shell.completions());
            Ok(())
        }
        _ => {
            run_repl(vm)?;
            Ok(())
        }
    }
}

pub fn finish(result: Result<(), std::io::Error>) -> ! {
    let code = match result {
        Ok(()) => 0,
        Err(e) => {
            eprintln!(
                "{}: {}",
                std::env::args().next().unwrap_or_else(|| "steel".into()),
                e
            );
            1
        }
    };

    process::exit(code);
}

#[test]
fn test_runner() {
    let args = SteelCliArgs {
        action: None,
        default_file: Some(PathBuf::from("cogs/test-runner.scm")),
        arguments: vec!["cogs/".to_string()],
    };

    run(args).unwrap()
}

#[test]
fn r5rs_test_suite() {
    let args = SteelCliArgs {
        action: None,
        default_file: Some(PathBuf::from("cogs/r5rs.scm")),
        arguments: vec![],
    };

    run(args).unwrap()
}

#[test]
fn r7rs_test_suite() {
    let args = SteelCliArgs {
        action: None,
        default_file: Some(PathBuf::from("cogs/r7rs.scm")),
        arguments: vec![],
    };

    run(args).unwrap()
}

/// Runs a group of R7RS benchmarks against the reduced ("small") inputs. The
/// full-size runs are driven by `r7rs-benchmarks/run.sh`.
#[cfg(test)]
fn run_r7rs_benchmarks(benches: &[&str]) {
    for bench in benches {
        let args = SteelCliArgs {
            action: None,
            default_file: Some(PathBuf::from(format!("r7rs-benchmarks/{bench}.scm"))),
            arguments: vec![],
        };

        run(args).unwrap();
    }
}

#[test]
fn r7rs_benchmark_test_suite_one() {
    run_r7rs_benchmarks(&[
        "ack", "cat", "cpstak", "diviter", "equal", "fibfp", "matrix", "mbrotz", "ntakl", "peval",
        "puzzle", "sboyer", "string", "tail", "wc",
    ]);
}

#[test]
fn r7rs_benchmark_test_suite_two() {
    run_r7rs_benchmarks(&[
        "array1",
        "chudnovsky",
        "ctak",
        "divrec",
        "fft",
        "gcbench",
        "maze",
        "mperm",
        "nucleic",
        "pi",
        "quicksort",
        "scheme",
        "sum",
        "tak",
    ]);
}

#[test]
fn r7rs_benchmark_test_suite_three() {
    run_r7rs_benchmarks(&[
        "browse",
        "compiler",
        "deriv",
        "dynamic",
        "fib",
        "graphs",
        "mazefun",
        "nboyer",
        "paraffins",
        "pnpoly",
        "ray",
        "simplex",
        "sum1",
        "takl",
    ]);
}

#[test]
fn r7rs_benchmark_test_suite_four() {
    run_r7rs_benchmarks(&[
        "bv2string",
        "conform",
        "destruc",
        "earley",
        "fibc",
        "lattice",
        "mbrot",
        "nqueens",
        "parsing",
        "primes",
        "read1",
        "slatex",
        "sumfp",
        "triangl",
    ]);
}

#[test]
fn syntax_test_suite() {
    let args = SteelCliArgs {
        action: None,
        default_file: Some(PathBuf::from("cogs/syntax-tests.scm")),
        arguments: vec![],
    };

    run(args).unwrap()
}

#[test]
fn serde_roundtrip() {
    let args = SteelCliArgs {
        action: None,
        default_file: Some(PathBuf::from("tests/roundtrip.scm")),
        arguments: vec![],
    };

    run(args).unwrap()
}
