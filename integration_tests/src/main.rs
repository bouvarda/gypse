//!
//! Integration tests: compile and execute sample source codes
//!
//! Run a sample from the project root: cargo run --release -- [sample name]
//!
use std::env;
use std::io::stdout;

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
    let stdlib_path = current_dir
        .join("compiler")
        .join("stdlib");

    compiler::compile(
        src_path.as_path(),
        stdlib_path.as_path(),
        binary_path.as_path(),
        false,
    ).expect(&format!("Cannot compile {}", test_example));

    //let flags: u8 = virtualmachine::FLAG_ENABLE_DEBUGGER | virtualmachine::FLAG_ENABLE_TRACE;
    let flags: u8 = 0;
    virtualmachine::run(binary_path.as_path(), Box::new(stdout()), flags);
}

#[cfg(test)]
mod tests {
    use std::fs;
    use std::fs::File;
    use std::path::Path;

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
        compile_and_run("substring")
    }

    #[test]
    fn test_out_of_bounds() {
        compile_and_run("out_of_bounds")
    }

    #[test]
    fn test_division_by_zero() {
        compile_and_run("division_by_zero")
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
    fn test_input() {
        compile_and_run_with_input("input", "Zoé\r\n\nlast line")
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
        let binary_path = dir.join(test_name);
        fs::write(&src_path, source).unwrap();
        compiler::compile(&src_path, Path::new("../compiler/stdlib/"), &binary_path, false)
            .expect("Cannot compile");
        virtualmachine::run_headless(&binary_path, Box::new(std::io::empty()), Box::new(std::io::stdout()), 0)
            .expect("The program has no canvas")
    }

    fn compile_and_run(test_name: &str) {
        compile_and_run_with_input(test_name, "")
    }

    fn compile_and_run_with_input(test_name: &str, input: &'static str) {
        let debug_ast = false;
        let debug_trace = false;

        let src_path = Path::new("./resources/").join(test_name)
            .with_extension("cool");

        // Create test_results directory if it doesn't exist
        let test_results_dir = Path::new("./test_results");
        std::fs::create_dir_all(test_results_dir)
            .expect("Failed to create test_results directory");

        let binary_path = test_results_dir.join(test_name);
        compiler::compile(
            src_path.as_path(),
            Path::new("../compiler/stdlib/"),
            binary_path.as_path(),
            debug_ast,
        )
        .expect("Cannot compile");

        let mut stdout_path = Path::new("./test_results/").join(test_name);
        stdout_path.set_extension("stdout.txt");
        let stdout_file = File::create(stdout_path.as_path()).expect("Cannot create stdout file");

        let mut flags: u8 = 0;
        if debug_trace {
            flags |= virtualmachine::FLAG_ENABLE_TRACE;
        }
        virtualmachine::run_headless(
            binary_path.as_path(),
            Box::new(input.as_bytes()),
            Box::new(stdout_file),
            flags,
        );

        let actual_stdout = fs::read_to_string(stdout_path).expect("Cannot read actual stdout");
        let mut expected = Path::new("./resources/").join(test_name);
        expected.set_extension("expected.txt");
        let mut expected_stdout =
            fs::read_to_string(expected).expect("Cannot read expected stdout");
        expected_stdout = expected_stdout.replace("\r\n", "\n");

        assert_eq!(actual_stdout, expected_stdout);
    }
}
