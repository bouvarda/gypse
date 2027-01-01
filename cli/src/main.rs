//!
//! Command line: compile and run programs
//!
use std::env;
use std::error::Error;
use std::ffi::OsString;
use std::fs;
use std::io::stdout;
use std::path::{Path, PathBuf};
use std::process::ExitCode;

const USAGE: &str = "\
Usage:
  gypse run <file>                      run a program, either a source file (.cool) or a built one
  gypse build <file.cool> [-o <output>] compile a program (default output: <file>.bin),
                                        its readable bytecode is written next to it (.asm)
  gypse help                            display this message

Exit code: 0 = success, 1 = the compilation or the program failed, 2 = incorrect usage";

const SOURCE_EXTENSION: &str = "cool";

#[derive(PartialEq, Debug)]
enum Command {
    Run(PathBuf),
    Build { source: PathBuf, output: PathBuf },
    Help,
}

fn parse_args(args: &[OsString]) -> Result<Command, String> {
    let Some((command, args)) = args.split_first() else {
        return Err(String::from("a command is expected"));
    };
    match command.to_str() {
        Some("help" | "-h" | "--help") => Ok(Command::Help),
        Some("run") => match args {
            [file] => Ok(Command::Run(PathBuf::from(file))),
            _ => Err(String::from("'run' expects one file")),
        },
        Some("build") => {
            let (source, output) = match args {
                [file] => (file, None),
                [file, option, output] if option == "-o" => (file, Some(output)),
                [option, output, file] if option == "-o" => (file, Some(output)),
                _ => {
                    return Err(String::from(
                        "'build' expects one file, and an optional output",
                    ))
                }
            };
            let source = PathBuf::from(source);
            let output = output.map_or(source.with_extension("bin"), PathBuf::from);
            // never overwrite the source, or the program by its readable bytecode
            if output == source
                || [SOURCE_EXTENSION, "asm"]
                    .iter()
                    .any(|e| has_extension(&output, e))
            {
                return Err(format!("invalid output file '{}'", output.display()));
            }
            Ok(Command::Build { source, output })
        }
        _ => Err(format!("unknown command '{}'", command.to_string_lossy())),
    }
}

fn has_extension(path: &Path, extension: &str) -> bool {
    path.extension()
        .is_some_and(|e| e.eq_ignore_ascii_case(extension))
}

fn run(file: &Path) -> Result<(), Box<dyn Error>> {
    let binary = if has_extension(file, SOURCE_EXTENSION) {
        compiler::compile(file, false)?.binary
    } else {
        fs::read(file).map_err(|e| format!("error: cannot read file '{}': {e}", file.display()))?
    };
    virtualmachine::run(binary, Box::new(stdout()), 0)?;
    Ok(())
}

fn main() -> ExitCode {
    let args: Vec<OsString> = env::args_os().skip(1).collect();
    let result = match parse_args(&args) {
        Ok(Command::Run(file)) => run(&file),
        Ok(Command::Build { source, output }) => {
            compiler::compile_to_file(&source, &output, false).map_err(Box::from)
        }
        Ok(Command::Help) => {
            println!("{USAGE}");
            Ok(())
        }
        Err(message) => {
            eprintln!("error: {message}\n\n{USAGE}");
            return ExitCode::from(2);
        }
    };
    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(error) => {
            eprintln!("{error}");
            ExitCode::FAILURE
        }
    }
}
