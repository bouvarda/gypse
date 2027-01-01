//!
//! Entry point to use compiler as a library
//!
use ast::{Import, Program};
use std::collections::HashSet;
use std::fs::{self, File};
use std::io::Write;
use std::path::{Path, PathBuf};
use types::{SOURCE_FILE_EXTENSION, STDLIB_ROOT};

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
mod type_checker;
mod types;
mod utils;

fn load_program_tree(
    import: &Import,
    source_path: &Path,
    stdlib_path: &Path,
    visited: &mut HashSet<Import>,
) -> Result<Program, CompileError> {
    info!("Load {}\n", import.parts.join("."));
    visited.insert(import.clone());

    let path = import_path(import, source_path, stdlib_path);
    let source = fs::read_to_string(&path).map_err(|e| Diagnostic {
        message: format!("cannot read file '{}': {e}", path.display()),
        location: None,
    })?;
    let mut program: Program = parser::parse_file(&path, source.clone())?;

    for sub_import in &program.imports {
        if !visited.contains(sub_import) {
            let sub_path = import_path(sub_import, source_path, stdlib_path);
            if !sub_path.is_file() {
                return Err(CompileError::from(Diagnostic {
                    message: format!(
                        "cannot find '{}' (expected file: {})",
                        sub_import.parts.join("."),
                        sub_path.display()
                    ),
                    location: Some(Location::new(&path, &source, sub_import.pos)),
                }));
            }
            let sub_program = load_program_tree(sub_import, source_path, stdlib_path, visited)?;
            program.classes.extend(sub_program.classes);
        }
    }
    Ok(program)
}

fn import_path(import: &Import, source_path: &Path, stdlib_path: &Path) -> PathBuf {
    let mut path = if import.parts[0] == STDLIB_ROOT {
        stdlib_path.join(import.parts[1..].join("/"))
    } else {
        source_path.join(import.parts.join("/"))
    };
    path.set_extension(&SOURCE_FILE_EXTENSION[1..]);
    path
}

/// Compile a program, all the errors found in the source code are returned
pub fn compile(
    main_source_path: &Path,
    stdlib_path: &Path,
    binary_path: &Path,
    debug_mode: bool,
) -> Result<(), CompileError> {
    let main_import = Import::new(main_source_path.file_name().unwrap().to_str().unwrap());
    let program = load_program_tree(
        &main_import,
        main_source_path.parent().unwrap(),
        stdlib_path,
        &mut HashSet::new(),
    )?;
    if debug_mode {
        print_ast(&program);
    }

    type_checker::check_program(&program)?;

    // run compiler on expanded AST
    let mut codegen = CodeGen::new(&program);
    let (bytecode, entry_label) = codegen.gen_program();

    // output text assembly
    let asm = bytecode.print_text_assembly(entry_label.as_str());
    let mut asm_path = binary_path.to_path_buf();
    asm_path.set_extension("asm");
    let mut output: File = File::create(asm_path)?;
    output.write(asm.as_bytes())?;

    // output executable assembly
    let mut executable = Executable::new(&bytecode);
    executable.gen_executable(&entry_label, binary_path, debug_mode)?;
    Ok(())
}
