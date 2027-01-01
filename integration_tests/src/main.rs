//!
//! Integration tests: compile and execute sample source codes
//!
//! Run a sample from the project root: cargo run --release -- [sample name]
//!
use std::io::stdout;
use std::process::exit;
use std::{env, fs};

fn main() {
    env::set_var("RUST_LOG", "INFO");
    env_logger::init();

    let test_example = env::args().nth(1).unwrap_or(String::from("mandelbrot"));
    
    // Get the current directory
    let current_dir = env::current_dir().expect("Failed to get current directory");
    
    let src_path = current_dir
        .join("integration_tests")
        .join("resources")
        .join(format!("{}.cool", test_example));
    
    // Create test_results directory if it doesn't exist
    let test_results_dir = current_dir
        .join("integration_tests")
        .join("test_results");
    std::fs::create_dir_all(&test_results_dir)
        .expect("Failed to create test_results directory");
        
    let binary_path = test_results_dir.join(&test_example);

    if let Err(error) = compiler::compile_to_file(&src_path, &binary_path, false) {
        eprintln!("{error}");
        exit(1);
    }

    //let flags: u8 = virtualmachine::FLAG_ENABLE_DEBUGGER | virtualmachine::FLAG_ENABLE_TRACE;
    let flags: u8 = 0;
    let binary = fs::read(&binary_path).expect("Cannot read the compiled program");
    if let Err(error) = virtualmachine::run(binary, Box::new(stdout()), flags) {
        eprintln!("{error}");
        exit(1);
    }
}

#[cfg(test)]
mod tests {
    use std::fs;
    use std::fs::File;
    use std::path::Path;
    use virtualmachine::{InputEvent, InputScript};

    #[test]
    fn test_arithmetic() {
        compile_and_run("arithmetic")
    }

    #[test]
    fn test_bitwise() {
        compile_and_run("bitwise")
    }

    #[test]
    fn test_fields() {
        compile_and_run("fields")
    }

    #[test]
    fn test_if_else() {
        compile_and_run("if_else")
    }

    #[test]
    fn test_list() {
        compile_and_run("list")
    }

    #[test]
    fn test_array() {
        compile_and_run("array")
    }

    #[test]
    fn test_method_call() {
        compile_and_run("method_call")
    }

    #[test]
    fn test_new_object() {
        compile_and_run("new_object")
    }

    #[test]
    fn test_string() {
        compile_and_run("string")
    }

    #[test]
    fn test_var_assign() {
        compile_and_run("var_assign")
    }

    #[test]
    fn test_while() {
        compile_and_run("while")
    }

    #[test]
    fn test_match() {
        compile_and_run("match")
    }

    #[test]
    fn test_hashmap() {
        compile_and_run("hashmap")
    }

    #[test]
    fn test_inheritance() {
        compile_and_run("inheritance")
    }

    #[test]
    fn test_qsort() {
        compile_and_run("qsort")
    }

    #[test]
    fn test_precedence() {
        compile_and_run("precedence")
    }

    #[test]
    fn test_numbers() {
        compile_and_run("numbers")
    }

    #[test]
    fn test_virtual() {
        compile_and_run("virtual")
    }

    #[test]
    fn test_bool() {
        compile_and_run("bool")
    }

    #[test]
    fn test_registers() {
        compile_and_run("registers")
    }

    #[test]
    fn test_substring() {
        compile_and_fail("substring", "substring(5, 50) is out of bounds (length: 12)", &["String.substring", "Main constructor"])
    }

    #[test]
    fn test_out_of_bounds() {
        compile_and_fail("out_of_bounds", "array index 2 is out of bounds (length: 2)", &["Array.put", "Main constructor"])
    }

    #[test]
    fn test_division_by_zero() {
        compile_and_fail("division_by_zero", "division by zero", &["Main constructor"])
    }

    #[test]
    fn test_inherited_fields() {
        compile_and_run("inherited_fields")
    }

    #[test]
    fn test_blocks() {
        compile_and_run("blocks")
    }

    #[test]
    fn test_match_inheritance() {
        compile_and_run("match_inheritance")
    }

    #[test]
    fn test_conditions() {
        compile_and_run("conditions")
    }

    #[test]
    fn test_strings_syntax() {
        compile_and_run("strings_syntax")
    }

    #[test]
    fn test_branches() {
        compile_and_run("branches")
    }

    // the expected errors are written in the source file: "// ERROR: message"
    #[test]
    fn test_type_errors() {
        let source = fs::read_to_string("./resources/errors/types.cool").unwrap();
        let expected: Vec<(usize, &str)> = source
            .lines()
            .enumerate()
            .filter_map(|(i, line)| Some((i + 1, line.split_once("// ERROR: ")?.1)))
            .collect();
        let errors = compile_errors("types", &source);
        let actual: Vec<(usize, &str)> = errors
            .iter()
            .map(|d| (d.location.as_ref().unwrap().line, d.message.as_str()))
            .collect();
        for error in &actual {
            assert!(expected.contains(error), "unexpected error: {error:?}");
        }
        for error in &expected {
            assert!(actual.contains(error), "missing error: {error:?}");
        }
        assert_eq!(actual, expected); // same order, no duplicate
    }

    #[test]
    fn test_program_errors() {
        for (name, source, line, message) in [
            ("no_main", "class A() {}", None, "the program has no 'Main' class"),
            ("variable", "class Main() { { foo; }; }", Some(1), "cannot find variable 'foo'"),
            ("main_args", "class Main(var a: Int) {}", Some(1), "class 'Main' cannot have arguments"),
            ("duplicate", "class Main() {}\nclass Main() {}", Some(2), "class 'Main' is already defined"),
            ("reserved", "class Main() {}\nclass Int() {}", Some(2), "'Int' is a reserved type name"),
            ("parent", "class Main() extends B() {}", Some(1), "cannot find parent class 'B'"),
            ("parent_type", "class Main() extends String() {}", Some(1), "cannot extend type 'String'"),
            ("itself", "class Main() extends Main() {}", Some(1), "class 'Main' extends itself"),
            ("syntax", "class Main() {\n  { 1 + ; };\n}", Some(2), "a value is expected here"),
        ] {
            let errors = compile_errors(name, source);
            let error = errors.first().unwrap();
            assert_eq!((error.message.as_str(), errors.len()), (message, 1));
            assert_eq!(error.location.as_ref().map(|l| l.line), line);
        }

        let errors = compile_errors("import", "\nimport std.foo.Bar;\nclass Main() {}");
        assert!(errors[0].message.starts_with("cannot find 'std.foo.Bar'"));
        assert_eq!(errors[0].location.as_ref().unwrap().line, 2);
    }

    fn compile_errors(name: &str, source: &str) -> Vec<compiler::Diagnostic> {
        let dir = Path::new("./test_results/errors");
        fs::create_dir_all(dir).expect("Failed to create test_results directory");
        let src_path = dir.join(name).with_extension("cool");
        fs::write(&src_path, source).unwrap();
        compiler::compile(&src_path, false)
            .err()
            .expect("The compilation must fail")
            .diagnostics
    }

    #[test]
    fn test_abort() {
        compile_and_fail(
            "abort",
            "Index out of bounds",
            &["Any.abort", "List.get", "Reader.read", "Reader.sum", "Reader constructor", "Main.start", "Main constructor"],
        )
    }

    #[test]
    fn test_heap_exhausted() {
        compile_and_fail(
            "heap_exhausted",
            "heap exhausted, cannot allocate an array of length 2000000000",
            &["Array.alloc", "Array constructor", "Main constructor"],
        )
    }

    #[test]
    fn test_call_stack_recursion() {
        let error = run_sample("recursion_error", "").unwrap_err();
        assert_eq!(error.message, "division by zero");
        assert_eq!(error.call_stack.len(), 101);
        assert_eq!(error.call_stack[0], "Main.countdown");
        assert_eq!(error.call_stack[100], "Main constructor");
    }

    #[test]
    fn test_invalid_binary() {
        for binary in [vec![], vec![0; 100]] {
            let error = virtualmachine::run_headless(binary, Box::new(std::io::empty()), Box::new(std::io::sink()), 0)
                .err().unwrap();
            assert_eq!(error.message, "this is not a Gypse program");
        }

        let mut binary = compiler::compile(Path::new("./resources/abort.cool"), false).unwrap().binary;
        binary.pop();
        let error = virtualmachine::run_headless(binary, Box::new(std::io::empty()), Box::new(std::io::sink()), 0)
            .err().unwrap();
        assert_eq!(error.message, "the program file is truncated");
    }

    #[test]
    fn test_input() {
        compile_and_run_with_input("input", "Zoé\r\n\nlast line")
    }

    #[test]
    fn test_array_fill() {
        compile_and_fail("array_fill", "fill(3, 6) is out of bounds (length: 5)", &["Array.fill", "Main constructor"])
    }

    #[test]
    fn test_random() {
        compile_and_run("random")
    }

    #[test]
    fn test_inputs() {
        let canvas = run_sample_with_script("inputs", "", vec![
            (10, InputEvent::KeyDown(b'A')),
            (10, InputEvent::KeyUp(b'A')), // too fast for "is_down", but not lost
            (10, InputEvent::KeyDown(b'B')),
            (10, InputEvent::KeyDown(common::KEY_LEFT)),
            (20, InputEvent::KeyDown(common::KEY_SHIFT)),
            (45, InputEvent::KeyUp(common::KEY_SHIFT)),
            (60, InputEvent::MouseMove(12, 7)),
            (60, InputEvent::MouseDown(common::MOUSE_LEFT)),
            (60, InputEvent::MouseUp(common::MOUSE_LEFT)),
            (70, InputEvent::MouseDown(common::MOUSE_RIGHT)),
            (90, InputEvent::MouseUp(common::MOUSE_RIGHT)),
            (100, InputEvent::CloseWindow),
        ]).expect("The program has failed").unwrap();

        // the rectangles are clipped
        for (i, pixel) in canvas.pixels.iter().enumerate() {
            let expected = match (i % 40, i / 40) {
                (x, y) if x < 5 && y < 5 => 0xFF0000,
                (x, y) if x >= 35 && y >= 25 => 0x0000FF,
                _ => 0,
            };
            assert_eq!(*pixel, expected, "pixel {i}");
        }
    }

    const SNAKE_HEAD: u32 = 0x8CDE78;
    const SNAKE_DEAD: u32 = 0x965A5A;
    const SNAKE_FOOD: u32 = 0xEB5757;

    // The snake starts at (5, 10) to the right, the first food is at (0, 0) as the time starts at 0.
    // The first move is 200 ms after the start, then there is one every 140 ms.
    #[test]
    fn test_snake_keyboard() {
        let mut script = vec![
            (100, InputEvent::KeyDown(common::KEY_SPACE)),
            (150, InputEvent::KeyDown(common::KEY_LEFT)), // U-turn: ignored
            (160, InputEvent::KeyDown(common::KEY_UP)),
            (1600, InputEvent::KeyDown(b'A')),
        ];
        // in the corner, just after eating
        let (canvas, output) = play_snake(&script, 2300);
        assert_eq!(output, "Best score: 1\n");
        assert_eq!(cell_color(&canvas, 0, 0), SNAKE_HEAD);
        assert_eq!(canvas.pixels.iter().filter(|p| **p == SNAKE_FOOD).count(), 176); // a new one

        // the snake hits the wall
        let (canvas, output) = play_snake(&script, 3000);
        assert_eq!(output, "Best score: 1\n");
        assert_eq!(cell_color(&canvas, 0, 0), SNAKE_DEAD);

        // play again: the best score is kept
        script.push((3000, InputEvent::KeyDown(common::KEY_ENTER)));
        let (canvas, output) = play_snake(&script, 3250);
        assert_eq!(output, "Best score: 1\n");
        assert_eq!(cell_color(&canvas, 6, 10), SNAKE_HEAD);
    }

    #[test]
    fn test_snake_mouse() {
        let script = vec![
            (50, InputEvent::MouseDown(common::MOUSE_LEFT)), // not on the button
            (60, InputEvent::MouseUp(common::MOUSE_LEFT)),
            (100, InputEvent::MouseMove(240, 240)),
            (100, InputEvent::MouseDown(common::MOUSE_LEFT)),
            (110, InputEvent::MouseUp(common::MOUSE_LEFT)),
            (350, InputEvent::MouseMove(200, 400)), // turn down after one move
            (350, InputEvent::MouseDown(common::MOUSE_LEFT)),
            (500, InputEvent::KeyDown(b'P')), // pause after two moves
        ];
        let (canvas, _) = play_snake(&script, 5000);
        assert_eq!(cell_color(&canvas, 6, 11), SNAKE_HEAD);
    }

    fn play_snake(script: &InputScript, end: u32) -> (virtualmachine::Screenshot, String) {
        let mut script = script.clone();
        script.push((end, InputEvent::CloseWindow));
        let program = compiler::compile(Path::new("./resources/snake.cool"), false).expect("Cannot compile");
        let stdout_path = Path::new("./test_results").join(format!("snake_{}_{end}.stdout.txt", script.len()));
        fs::create_dir_all("./test_results").expect("Failed to create test_results directory");
        let stdout = Box::new(File::create(&stdout_path).unwrap());
        let canvas = virtualmachine::run_scripted(program.binary, Box::new(std::io::empty()), stdout, script, 0)
            .expect("The program has failed")
            .expect("The program has no canvas");
        (canvas, fs::read_to_string(stdout_path).unwrap())
    }

    // color of the corner of a cell, inside of its border
    fn cell_color(canvas: &virtualmachine::Screenshot, col: usize, row: usize) -> u32 {
        canvas.pixels[(40 + row * 20 + 2) * canvas.width + col * 20 + 2]
    }

    #[test]
    fn test_draw_simple() {
        let source = fs::read_to_string("./resources/draw_simple.cool").unwrap();
        let canvas = draw("draw_simple", &source);
        assert_eq!((canvas.width, canvas.height), (800, 600));
        for (i, pixel) in canvas.pixels.iter().enumerate() {
            let (x, y) = (i % 800, i / 800);
            let expected = if x < 320 && y < 200 { 0x00FF00 } else { 0 };
            assert_eq!(*pixel, expected, "pixel ({x}, {y})");
        }
    }

    #[test]
    fn test_mandelbrot() {
        // same program on a smaller canvas, to be fast enough without compiler optimizations
        const SIZE: usize = 80;
        let source = fs::read_to_string("./resources/mandelbrot.cool").unwrap();
        let small_source = source.replace("(50, 500, 500)", &format!("(50, {SIZE}, {SIZE})"));
        assert_ne!(source, small_source);

        let canvas = draw("mandelbrot", &small_source);
        assert_eq!((canvas.width, canvas.height), (SIZE, SIZE));
        for (i, pixel) in canvas.pixels.iter().enumerate() {
            let (x, y) = (i % SIZE, i / SIZE);
            assert_eq!(*pixel, mandelbrot_color(x, y, SIZE), "pixel ({x}, {y})");
        }
        // sanity check of the reference: inside and outside of the set
        assert_eq!(canvas.pixels[SIZE / 2 * SIZE + SIZE * 3 / 4], 0);
        assert_ne!(canvas.pixels[0], 0);
    }

    // reference implementation of mandelbrot.cool
    fn mandelbrot_color(x: usize, y: usize, size: usize) -> u32 {
        let coef = 2.5f32 / size as f32;
        let (cx, cy) = (-2.0 + x as f32 * coef, -1.25 + y as f32 * coef);
        let (mut xn, mut yn, mut n) = (0f32, 0f32, 0u32);
        while xn * xn + yn * yn < 4.0 && n < 50 {
            (xn, yn) = (xn * xn - yn * yn + cx, 2.0 * xn * yn + cy);
            n += 1;
        }
        let light = n * 255 / 50;
        if n == 50 { 0 } else { light << 16 | light << 8 | 255 }
    }

    // compile and run a program without opening a window, return its canvas
    fn draw(test_name: &str, source: &str) -> virtualmachine::Screenshot {
        let dir = Path::new("./test_results/headless");
        fs::create_dir_all(dir).expect("Failed to create test_results directory");
        let src_path = dir.join(test_name).with_extension("cool");
        fs::write(&src_path, source).unwrap();
        let program = compiler::compile(&src_path, false).expect("Cannot compile");
        virtualmachine::run_headless(program.binary, Box::new(std::io::empty()), Box::new(std::io::stdout()), 0)
            .expect("The program has failed")
            .expect("The program has no canvas")
    }

    fn compile_and_run(test_name: &str) {
        compile_and_run_with_input(test_name, "")
    }

    fn compile_and_run_with_input(test_name: &str, input: &'static str) {
        run_sample(test_name, input).expect("The program has failed");
    }

    // the output before the error is also verified
    fn compile_and_fail(test_name: &str, message: &str, call_stack: &[&str]) {
        let error = run_sample(test_name, "").expect_err("The program must fail");
        assert_eq!(error.message, message);
        assert_eq!(error.call_stack, call_stack);
    }

    fn run_sample(test_name: &str, input: &'static str) -> Result<(), virtualmachine::RuntimeError> {
        run_sample_with_script(test_name, input, vec![]).map(|_| ())
    }

    fn run_sample_with_script(test_name: &str, input: &'static str, script: InputScript) -> Result<Option<virtualmachine::Screenshot>, virtualmachine::RuntimeError> {
        let debug_mode = false;
        let src_path = Path::new("./resources/").join(test_name)
            .with_extension("cool");

        // Create test_results directory if it doesn't exist
        let test_results_dir = Path::new("./test_results");
        fs::create_dir_all(test_results_dir)
            .expect("Failed to create test_results directory");

        let binary_path = test_results_dir.join(test_name);
        compiler::compile_to_file(&src_path, &binary_path, debug_mode).expect("Cannot compile");
        let binary = fs::read(&binary_path).unwrap();

        let stdout_path = binary_path.with_extension("stdout.txt");
        let stdout_file = File::create(&stdout_path).expect("Cannot create stdout file");
        let result = virtualmachine::run_scripted(binary, Box::new(input.as_bytes()), Box::new(stdout_file), script, 0);

        let actual_stdout = fs::read_to_string(stdout_path).expect("Cannot read actual stdout");
        let expected_stdout = fs::read_to_string(src_path.with_extension("expected.txt"))
            .expect("Cannot read expected stdout")
            .replace("\r\n", "\n");
        assert_eq!(actual_stdout, expected_stdout);
        result
    }
}
