//!
//! Compilation errors reported to the user, with their location in the source code
//!
use std::fmt::{Debug, Display, Formatter};
use std::hash::{Hash, Hasher};
use std::io;
use std::path::{Path, PathBuf};

/// Offset (in bytes) of an AST node in its source file.
/// It is ignored when comparing AST nodes: two identical expressions are equal wherever they are.
#[derive(Debug, Clone, Copy, Default)]
pub struct Pos(pub usize);

impl PartialEq for Pos {
    fn eq(&self, _other: &Self) -> bool {
        true
    }
}

impl Eq for Pos {}

impl Hash for Pos {
    fn hash<H: Hasher>(&self, _state: &mut H) {}
}

#[derive(PartialEq, Debug, Clone)]
pub struct Location {
    pub file: PathBuf,
    pub line: usize,   // starts at 1
    pub column: usize, // starts at 1, in characters
    source_line: String,
    width: usize, // number of characters to underline
}

impl Location {
    pub fn new(file: &Path, source: &str, pos: Pos) -> Location {
        let offset = pos.0.min(source.len());
        let line_start = source[..offset].rfind('\n').map_or(0, |i| i + 1);
        let word_size = source[offset..]
            .chars()
            .take_while(|c| c.is_alphanumeric() || *c == '_')
            .count();
        Location {
            file: file.to_path_buf(),
            line: source[..offset].matches('\n').count() + 1,
            column: source[line_start..offset].chars().count() + 1,
            source_line: source[line_start..]
                .lines()
                .next()
                .unwrap_or_default()
                .to_string(),
            width: word_size.max(1),
        }
    }
}

#[derive(PartialEq, Debug, Clone)]
pub struct Diagnostic {
    pub message: String,
    pub location: Option<Location>,
}

impl Display for Diagnostic {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        writeln!(f, "error: {}", self.message)?;
        if let Some(l) = &self.location {
            let line = l.line.to_string();
            let margin = " ".repeat(line.len());
            // keep the tabs to stay aligned with the source line
            let indent: String = l
                .source_line
                .chars()
                .take(l.column - 1)
                .map(|c| if c == '\t' { '\t' } else { ' ' })
                .collect();
            let file = l.file.display();
            writeln!(f, "{margin}--> {file}:{line}:{}", l.column)?;
            writeln!(f, "{margin} |")?;
            writeln!(f, "{line} | {}", l.source_line)?;
            writeln!(f, "{margin} | {indent}{}", "^".repeat(l.width))?;
        }
        Ok(())
    }
}

/// All the errors found in a program
pub struct CompileError {
    pub diagnostics: Vec<Diagnostic>,
}

impl Display for CompileError {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        for diagnostic in &self.diagnostics {
            writeln!(f, "{diagnostic}")?;
        }
        match self.diagnostics.len() {
            1 => write!(f, "compilation failed with 1 error"),
            n => write!(f, "compilation failed with {n} errors"),
        }
    }
}

// used by unwrap() and expect()
impl Debug for CompileError {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(f, "\n{self}")
    }
}

impl std::error::Error for CompileError {}

impl From<Diagnostic> for CompileError {
    fn from(diagnostic: Diagnostic) -> Self {
        CompileError {
            diagnostics: vec![diagnostic],
        }
    }
}

impl From<io::Error> for CompileError {
    fn from(error: io::Error) -> Self {
        CompileError::from(Diagnostic {
            message: error.to_string(),
            location: None,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_display() {
        let source = "class Main() {\r\n\té = foo;\r\n}";
        let diagnostic = Diagnostic {
            message: String::from("cannot find 'foo'"),
            location: Some(Location::new(
                Path::new("main.cool"),
                source,
                Pos(source.find("foo").unwrap()),
            )),
        };
        assert_eq!(
            diagnostic.to_string(),
            "error: cannot find 'foo'\n --> main.cool:2:6\n  |\n2 | \té = foo;\n  | \t    ^^^\n"
        );
    }
}
