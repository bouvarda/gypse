pub const SOURCE_FILE_EXTENSION: &str = ".cool";

pub const STDLIB_ROOT: &str = "std";

pub const STDLIB_IMPLICIT_IMPORTS: [&str; 2] = [ANY_TYPE, STRING_TYPE];

pub const ANY_TYPE: &str = "Any";
pub const UNIT_TYPE: &str = "Unit";
pub const NULL_TYPE: &str = "Null";
pub const UNKNOWN_TYPE: &str = "?"; // type of an invalid expression, only used by the type checker

pub const INT_TYPE: &str = "Int";
pub const FLOAT_TYPE: &str = "Float";
pub const BOOL_TYPE: &str = "Bool";
pub const STRING_TYPE: &str = "String";

pub const PRIMITIVE_TYPES: [&str; 3] = [INT_TYPE, FLOAT_TYPE, BOOL_TYPE];

pub const MAIN_CLASS: &str = "Main";
pub const CTOR_NAME: &str = "__init__";
pub const VTABLE_NAME: &str = "__vtable__";
