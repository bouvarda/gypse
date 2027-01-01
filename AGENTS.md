# AGENTS.md

Gypse is a compiler and a virtual machine for a toy language inspired from COOL, written in Rust. It is a learning project: prefer simple, readable code over completeness. `README.md` is the presentation of the project. The reference is in `docs/`: `language.md` (language and standard library), `compiler.md` (phases, executable format) and `virtual-machine.md` (VM design); keep it up to date when one of them changes.

## Commands

Run everything from the project root:

```bash
cargo build --workspace               # "cargo build" alone skips the command line
cargo test --workspace                # all the tests, no window is opened
cargo test -p compiler                # a single crate
cargo test -p integration_tests qsort # a single sample
cargo run --release                   # mandelbrot, opens a window until it is closed
cargo run --release -- snake          # game using the keyboard and the mouse
cargo run --release -- draw_simple    # any other sample of integration_tests/resources
cargo run --release -p gypse -- run path/to/file.cool   # command line, see its usage with "help"
```

Use `--release` for the graphics samples, they are slow otherwise.

## Project structure

- `cli/`: the `gypse` command (`run`, `build`), its tests run the real executable
- `compiler/`: `.cool` source to binary, entry points `compile` (in memory) and `compile_to_file`
  - `parser.rs`, `ast.rs`: source to AST, operator precedence is in `Op::precedence`
  - `type_checker.rs`: semantic check of the whole program, the code generation relies on it
  - `diagnostics.rs`: compilation errors and their location
  - `inference.rs`: static type of a valid expression, used by the code generation
  - `codegen.rs`, `bytecode.rs`, `scope.rs`: AST to bytecode, with unlimited virtual registers
  - `linear_scan_allocator.rs`: virtual to physical registers, stack frame layout
  - `executable.rs`: binary encoding
  - `stdlib/`: standard library, written in COOL, embedded in the compiler by `stdlib.rs` which also finds the imported files
- `virtualmachine/`: runs the binary, entry points `run` and `run_headless`
  - `cpu.rs`: instruction decoding and execution
  - `memory.rs`, `paging.rs`, `heap.rs`: virtual memory and allocation
  - `runtime_error.rs`: error returned when a program fails, with its call stack
  - `syscall.rs`: IO, arrays, strings, canvas, keyboard, mouse, time
  - `graphics_thread.rs`: window showing the canvas, and source of the input events
  - `input.rs`: state of the keyboard and the mouse
  - `clock.rs`: real time, or virtual time with scripted input events
  - `debugger.rs`: step-by-step debugger
- `common/`: executable header, opcodes, register codes and syscall numbers shared by both sides
- `integration_tests/`: sample programs, their expected output, and the runner

## Rules to keep in mind

- **Opcodes**: a new one must be added in `common`, `bytecode.rs` (definition, expansion, printing), `linear_scan_allocator.rs` (`operands_mut`), `executable.rs` (size and encoding, they must match) and `cpu.rs`.
- **Syscalls**: declare the method with `= syscall` in the stdlib, map `Class::method` to a number in `common`, and implement it in `syscall.rs`.
- **Key codes**: they are defined in `common`, and must be the same in `Keyboard.cool` and `Mouse.cool`.
- **Calls**: between the update of SB and the `call` instruction, SB already points to the new frame. Only use CR there: a virtual register may be spilled to an address relative to SB.
- **Stack frame**: its size is fixed and reserved at the beginning of the method. Each local variable has its own slot for the whole method, emitted from `SB - 8`, then shifted down by the allocator to make room for the saved and spilled registers.
- **Object layout**: always use `Class::all_fields`, which puts the inherited fields first. A child class must have the fields of its parent at the same place.
- **Compilation errors**: report an incorrect program with a diagnostic in `type_checker.rs`, never with a panic. In the code generation, a panic is a bug of the compiler. A new type rule must be the same in `type_checker.rs` and `inference.rs`.
- **Runtime errors**: return `Interruption::ProcessFault` with a message, never panic in the VM because of an incorrect program. `CPU::call_stack` depends on the layout of the stack frames.
- **Executable format**: increment `EXEC_VERSION` in `common` when it changes.
- **Values**: every value is a 4-byte word, `Bool` included. Int operands must be converted explicitly when a Float is expected.
- **Physical memory**: contiguous virtual pages are not always contiguous in physical memory.
- **Imports**: a file has the name of its class, with the same case (`std.graphics.RGB` is `graphics/RGB.cool`). Add a new stdlib file to the list in `stdlib.rs`, a test verifies it.

## Language example

```cool
import std.collection.Array;

class Main() {
    def sum(array: Array): Int = {
        var i: Int = 0;
        var result: Int = 0;
        while (i < array.length) {
            var value: Int = array.get(i); // Any must be assigned to an Int before using operators
            result = result + value;
            i = i + 1;
        };
        result
    };

    {
        var array: Array = new Array(2);
        array.put(0, 10);
        array.put(1, 20);
        out_int(sum(array));
    };
}
```

Statements are separated by `;`, including after the `}` of a block, and the last expression of a block is its value.

## Tests

- Every bug fix or feature needs a test. For the language or the VM, add `<name>.cool` and `<name>.expected.txt` in `integration_tests/resources`, and a `test_<name>` function in `integration_tests/src/main.rs`.
- For a compilation error, add a line to `integration_tests/resources/errors/types.cool` ending with `// ERROR: <message>`, or a source in `test_program_errors`.
- Test graphics with `virtualmachine::run_headless`, which returns the pixels of the canvas. It also takes the standard input of the program.
- Test the keyboard and the mouse with `virtualmachine::run_scripted`: the time only advances when the program sleeps. A program looping on `is_open` needs a `CloseWindow` event.
- For a program stopped by a runtime error, use `compile_and_fail`: it checks the message, the call stack, and the output before the error.

## Debugging

- The bytecode of a compiled program is written next to its binary, as `.asm`.
- The trace (`FLAG_ENABLE_TRACE`) needs a program compiled with `debug_mode`, which also prints the AST.
- `FLAG_ENABLE_DEBUGGER` pauses the program at startup. Calling `breakpoint()` in a program also pauses it, even without the flag. The commands are listed in `docs/virtual-machine.md`.

## Known limitations

- Values of type `Any` are not checked when used as another type: a wrong type gives wrong results.
- The parser stops at the first syntax error.
- The window is frozen while a program waits for `in_string`.
- `String.length` and `substring` count bytes, not characters.
- No garbage collector, memory is never freed.
