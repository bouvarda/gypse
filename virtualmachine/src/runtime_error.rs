use std::fmt::{Display, Formatter};

/// Error that stopped a program
#[derive(PartialEq, Debug, Clone)]
pub struct RuntimeError {
    pub message: String,
    /// Methods being executed, the most recent call first
    pub call_stack: Vec<String>,
}

// The beginning and the end are enough to understand a deep recursion
const MAX_DISPLAYED_CALLS: usize = 20;

impl Display for RuntimeError {
    fn fmt(&self, f: &mut Formatter<'_>) -> std::fmt::Result {
        write!(f, "runtime error: {}", self.message)?;
        let count = self.call_stack.len();
        for (i, method) in self.call_stack.iter().enumerate() {
            if count <= MAX_DISPLAYED_CALLS || i < MAX_DISPLAYED_CALLS / 2 || i >= count - MAX_DISPLAYED_CALLS / 2 {
                write!(f, "\n  at {method}")?;
            } else if i == MAX_DISPLAYED_CALLS / 2 {
                write!(f, "\n  ... {} more calls", count - MAX_DISPLAYED_CALLS)?;
            }
        }
        Ok(())
    }
}

impl std::error::Error for RuntimeError {}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_display() {
        let mut error = RuntimeError {
            message: String::from("oops"),
            call_stack: vec![String::from("A.f"), String::from("Main constructor")],
        };
        assert_eq!(error.to_string(), "runtime error: oops\n  at A.f\n  at Main constructor");

        error.call_stack = (0..100).map(|i| format!("m{i}")).collect();
        let text = error.to_string();
        assert!(text.contains("\n  at m9\n  ... 80 more calls\n  at m90\n"), "{text}");
        assert!(text.ends_with("at m99"));
    }
}
