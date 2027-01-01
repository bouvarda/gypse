//!
//! Run the real command line, from a directory that is not the one of the project
//!
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

// create an empty directory for a test
fn test_dir(name: &str) -> PathBuf {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join(name);
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).unwrap();
    dir
}

// run a command, return its exit code, stdout and stderr
fn gypse(dir: &Path, args: &[&str]) -> (i32, String, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_gypse"))
        .args(args)
        .current_dir(dir)
        .output()
        .unwrap();
    let text = |bytes: Vec<u8>| String::from_utf8(bytes).unwrap().replace("\r\n", "\n");
    (
        output.status.code().unwrap(),
        text(output.stdout),
        text(output.stderr),
    )
}

fn list_files(dir: &Path) -> Vec<String> {
    let entries = fs::read_dir(dir).unwrap().flatten();
    let mut names: Vec<String> = entries
        .map(|e| e.file_name().into_string().unwrap())
        .collect();
    names.sort();
    names
}

#[test]
fn test_run() {
    let dir = test_dir("run");
    fs::create_dir(dir.join("my dir")).unwrap();
    // with an import of the standard library, and one relative to the source file
    let source = "import std.collection.List; import Hello;
        class Main() { { out_string(new Hello().text()); out_int(new List().len()); }; }";
    fs::write(dir.join("my dir/my.prog.cool"), source).unwrap();
    fs::write(
        dir.join("my dir/Hello.cool"),
        "class Hello() { def text(): String = \"hello\"; }",
    )
    .unwrap();

    let expected = (0, String::from("hello0"), String::new());
    assert_eq!(gypse(&dir, &["run", "my dir/my.prog.cool"]), expected);
    assert_eq!(
        gypse(&dir.join("my dir"), &["run", "my.prog.cool"]),
        expected
    );
    // no build file
    assert_eq!(
        list_files(&dir.join("my dir")),
        ["Hello.cool", "my.prog.cool"]
    );
}

#[test]
fn test_import_case() {
    let dir = test_dir("import_case");
    fs::write(dir.join("Hello.cool"), "class Hello() {}").unwrap();
    for import in ["hello", "std.graphics.rgb"] {
        fs::write(
            dir.join("main.cool"),
            format!("import {import};\nclass Main() {{}}"),
        )
        .unwrap();
        let (code, _, stderr) = gypse(&dir, &["run", "main.cool"]);
        assert_eq!(code, 1);
        assert!(
            stderr.starts_with(&format!("error: cannot find '{import}'")),
            "{stderr}"
        );
    }
}

#[test]
fn test_build() {
    let dir = test_dir("build");
    fs::write(dir.join("main.cool"), "class Main() { { out_int(42); }; }").unwrap();

    let success = (0, String::new(), String::new());
    assert_eq!(gypse(&dir, &["build", "main.cool"]), success);
    assert_eq!(list_files(&dir), ["main.asm", "main.bin", "main.cool"]);
    assert_eq!(gypse(&dir, &["run", "main.bin"]).1, "42");

    assert_eq!(gypse(&dir, &["build", "main.cool", "-o", "other"]), success);
    assert_eq!(gypse(&dir, &["run", "other"]).1, "42");
}

#[test]
fn test_compile_error() {
    let dir = test_dir("compile_error");
    fs::write(dir.join("main.cool"), "class Main() { { foo; }; }").unwrap();
    for command in ["run", "build"] {
        let (code, stdout, stderr) = gypse(&dir, &[command, "main.cool"]);
        assert_eq!((code, stdout.as_str()), (1, ""));
        assert!(
            stderr.starts_with("error: cannot find variable 'foo'"),
            "{stderr}"
        );
        assert!(stderr.contains("main.cool:1:18"), "{stderr}");
    }
    assert_eq!(list_files(&dir), ["main.cool"]);
}

#[test]
fn test_runtime_error() {
    let dir = test_dir("runtime_error");
    let source = "class Main() {
        def fail(zero: Int): Int = 1 / zero;
        { out_string(\"before\"); out_int(fail(0)); };
    }";
    fs::write(dir.join("main.cool"), source).unwrap();
    assert_eq!(
        gypse(&dir, &["run", "main.cool"]),
        (
            1,
            String::from("before"),
            String::from(
                "runtime error: division by zero\n  at Main.fail\n  at Main constructor\n"
            )
        )
    );
}

#[test]
fn test_usage() {
    let dir = test_dir("usage");
    let (code, stdout, _) = gypse(&dir, &["help"]);
    assert_eq!(code, 0);
    assert!(stdout.starts_with("Usage:"));

    let incorrect: [&[&str]; 6] = [
        &[],
        &["foo"],
        &["run"],
        &["run", "a", "b"],
        &["build", "a.cool", "-o"],
        &["build", "a.cool", "-o", "a.cool"],
    ];
    for args in incorrect {
        let (code, stdout, stderr) = gypse(&dir, args);
        assert_eq!((code, stdout.as_str()), (2, ""), "{args:?}");
        assert!(stderr.contains("Usage:"), "{args:?}");
    }

    for file in ["missing.cool", "missing.bin", "."] {
        let (code, _, stderr) = gypse(&dir, &["run", file]);
        assert_eq!(code, 1);
        assert!(stderr.starts_with("error: cannot read file"), "{stderr}");
    }
}
