//!
//! Standard library: its source files are embedded in the compiler, so it does not depend on where
//! the compiler is installed
//!
use crate::types::SOURCE_FILE_EXTENSION;
use std::path::{Path, PathBuf};
use std::{fs, io};

/// Root of the virtual paths of the embedded files, as displayed in the compilation errors
const STDLIB_DIR: &str = "<stdlib>";

macro_rules! embed {
    ($($name:literal),* $(,)?) => {
        [$(($name, include_str!(concat!("../stdlib/", $name, ".cool")))),*]
    };
}

// A file is named after its class, with the same case
const FILES: [(&str, &str); 13] = embed![
    "Any",
    "String",
    "collection/Array",
    "collection/HashMap",
    "collection/List",
    "collection/Tuple",
    "graphics/Canvas",
    "graphics/RGB",
    "input/Keyboard",
    "input/Mouse",
    "utils/ArrayUtils",
    "utils/Random",
    "utils/Time",
];

fn find(path: &Path) -> Option<&'static str> {
    let name = path.strip_prefix(STDLIB_DIR).ok()?.to_str()?;
    let name = name.replace('\\', "/");
    let name = name.strip_suffix(SOURCE_FILE_EXTENSION)?;
    FILES.iter().find(|(n, _)| *n == name).map(|(_, s)| *s)
}

/// Path of the source file of an import, None if it does not exist.
/// The case of the names must be exact on all the platforms.
pub fn resolve_import(parts: &[String], source_dir: &Path, stdlib_root: &str) -> Option<PathBuf> {
    let is_stdlib = parts[0] == stdlib_root;
    let (mut path, names) = if is_stdlib {
        (PathBuf::from(STDLIB_DIR), &parts[1..])
    } else {
        (source_dir.to_path_buf(), parts)
    };
    for (i, name) in names.iter().enumerate() {
        let mut file_name = name.clone();
        if i == names.len() - 1 {
            file_name.push_str(SOURCE_FILE_EXTENSION);
        }
        if !is_stdlib && !contains_exact_name(&path, &file_name) {
            return None;
        }
        path.push(file_name);
    }
    let exists = if is_stdlib {
        find(&path).is_some()
    } else {
        path.is_file()
    };
    exists.then_some(path)
}

// "is_file" is not enough: it ignores the case on Windows
fn contains_exact_name(dir: &Path, name: &str) -> bool {
    fs::read_dir(dir).is_ok_and(|entries| entries.flatten().any(|e| e.file_name() == name))
}

/// Read a source file, either from the disk or from the standard library
pub fn read_source(path: &Path) -> io::Result<String> {
    match find(path) {
        Some(source) => Ok(source.to_string()),
        None => fs::read_to_string(path),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // names of all the files of a directory, as they are really written on the disk
    fn list_files(dir: &Path, prefix: &str, names: &mut Vec<String>) {
        for entry in fs::read_dir(dir).unwrap().flatten() {
            let name = format!("{prefix}{}", entry.file_name().to_str().unwrap());
            if entry.path().is_dir() {
                list_files(&entry.path(), &format!("{name}/"), names);
            } else {
                names.push(name);
            }
        }
    }

    #[test]
    fn test_embedded_names_match_the_files() {
        let mut actual = vec![];
        let dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("stdlib");
        list_files(&dir, "", &mut actual);
        actual.sort();
        let mut expected: Vec<String> = FILES.iter().map(|(n, _)| format!("{n}.cool")).collect();
        expected.sort();
        assert_eq!(actual, expected);
    }

    #[test]
    fn test_resolve_import() {
        let dir = Path::new(env!("CARGO_MANIFEST_DIR"));
        let resolve = |import: &str| {
            let parts: Vec<String> = import.split('.').map(String::from).collect();
            resolve_import(&parts, dir, "std")
        };
        assert!(resolve("std.graphics.RGB").is_some());
        assert!(resolve("std.graphics.rgb").is_none());
        assert!(resolve("std.Graphics.RGB").is_none());
        assert!(resolve("std").is_none());

        // the same rule applies to the files of the user
        assert!(resolve("stdlib.graphics.RGB").is_some());
        assert!(resolve("stdlib.graphics.rgb").is_none());
        assert!(resolve("Stdlib.graphics.RGB").is_none());
        assert!(resolve("stdlib.graphics").is_none());
    }
}
