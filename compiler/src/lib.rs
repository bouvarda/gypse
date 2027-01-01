//!
//! Entry point to use compiler as a library
//!
use ast::Program;
use std::collections::HashSet;
use std::fs;
use std::path::{Path, PathBuf};
use types::STDLIB_ROOT;

use crate::codegen::CodeGen;
use crate::executable::Executable;
use crate::utils::print_ast;
use log::info;

pub use crate::diagnostics::{CompileError, Diagnostic, Location};

mod ast;
mod bytecode;
mod codegen;
mod diagnostics;
mod executable;
mod inference;
mod linear_scan_allocator;
mod parser;
mod scope;
mod stdlib;
mod type_checker;
mod types;
mod utils;

// Load a source file and all its imports, "visited" contains the files already loaded
fn load_program_tree(
    path: &Path,
    source_dir: &Path,
    visited: &mut HashSet<PathBuf>,
) -> Result<Program, CompileError> {
    info!("Load {}", path.display());
    visited.insert(path.to_path_buf());

    let source = stdlib::read_source(path).map_err(|e| Diagnostic {
        message: format!("cannot read file '{}': {e}", path.display()),
        location: None,
    })?;
    let mut program: Program = parser::parse_file(path, source.clone())?;

    for import in &program.imports {
        let Some(import_path) = stdlib::resolve_import(&import.parts, source_dir, STDLIB_ROOT)
        else {
            let name = import.parts.join(".");
            return Err(CompileError::from(Diagnostic {
                message: format!("cannot find '{name}' (the case of the file name must match)"),
                location: Some(Location::new(path, &source, import.pos)),
            }));
        };
        if !visited.contains(&import_path) {
            let sub_program = load_program_tree(&import_path, source_dir, visited)?;
            program.classes.extend(sub_program.classes);
        }
    }
    Ok(program)
}

pub struct CompiledProgram {
    /// Executable for the virtual machine
    pub binary: Vec<u8>,
    /// Readable version of the bytecode
    pub assembly: String,
}

/// Compile a program in memory, all the errors found in the source code are returned
pub fn compile(source_path: &Path, debug_mode: bool) -> Result<CompiledProgram, CompileError> {
    // the imports are relative to the directory of the main file
    let source_dir = match source_path.parent() {
        Some(dir) if dir != Path::new("") => dir,
        _ => Path::new("."),
    };
    let main_path = match source_path.file_name() {
        Some(name) => source_dir.join(name),
        None => source_path.to_path_buf(), // not a file, reported when reading it
    };
    let program = load_program_tree(&main_path, source_dir, &mut HashSet::new())?;
    if debug_mode {
        print_ast(&program);
    }

    type_checker::check_program(&program)?;

    // run compiler on expanded AST
    let mut codegen = CodeGen::new(&program);
    let (bytecode, entry_label) = codegen.gen_program();

    Ok(CompiledProgram {
        assembly: bytecode.print_text_assembly(entry_label.as_str()),
        binary: Executable::new(&bytecode).gen_executable(&entry_label, debug_mode),
    })
}

/// Compile a program in a file, its readable bytecode is written next to it (.asm)
pub fn compile_to_file(
    source_path: &Path,
    binary_path: &Path,
    debug_mode: bool,
) -> Result<(), CompileError> {
    let program = compile(source_path, debug_mode)?;
    fs::write(binary_path.with_extension("asm"), program.assembly)?;
    fs::write(binary_path, program.binary)?;
    Ok(())
}
