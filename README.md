# Gypse

**A programming language, its compiler and its virtual machine, built from scratch in Rust.**

Write a program in a small object-oriented language, compile it to a custom bytecode, and run it on a 32-bit virtual machine with its own registers, paged memory, syscalls and graphics. Everything below is written in that language and runs on that machine:

<table>
  <tr>
    <td align="center"><img src="docs/images/snake.gif" alt="Snake game running on the Gypse virtual machine" width="400"></td>
    <td align="center"><img src="docs/images/mandelbrot.png" alt="Mandelbrot set drawn by the Gypse virtual machine" width="367"></td>
  </tr>
  <tr>
    <td align="center"><a href="integration_tests/resources/snake.cool"><code>snake.cool</code></a>: keyboard, mouse and animation</td>
    <td align="center"><a href="integration_tests/resources/mandelbrot.cool"><code>mandelbrot.cool</code></a>: floating-point math in under 50 lines</td>
  </tr>
</table>

Gypse is a learning project, made to discover Rust and to understand what happens between a source file and a running program. It is not intended for real use, just for fun.

## Quick start

You only need [Rust](https://www.rust-lang.org/tools/install):

```bash
git clone https://github.com/bouvarda/gypse.git
cd gypse
cargo run --release -- snake        # arrow keys, WASD or mouse, Space to start
cargo run --release -- mandelbrot
```

Close the window or press Escape to quit.

## The language

It is derived from [COOL](https://web.archive.org/web/20210823043833/http://www.cs.uwm.edu/classes/cs654/handout/cool-manual.pdf), the Classroom Object-Oriented Language:

```cool
class Shape(var name: String) {
    virtual def area(): Float = 0.0;

    def describe(): Unit = {
        out_string(name);
        out_string(": ");
        out_float(area(), 2);
        out_nl();
    };
}

class Circle(var radius: Float) extends Shape("circle") {
    def area(): Float = 3.14159 * radius * radius;
}

class Square(var side: Float) extends Shape("square") {
    def area(): Float = side * side;
}

class Main() {
    {
        new Circle(2).describe();   // circle: 12.57
        new Square(3).describe();   // square: 9.00
    };
}
```

Save it as `shapes.cool`, then install the `gypse` command and run it:

```bash
cargo install --path cli

gypse run shapes.cool               # compile and run, without creating any file
gypse build shapes.cool             # create shapes.bin, and its readable bytecode shapes.asm
gypse build shapes.cool -o output   # create output and output.asm
gypse run shapes.bin                # run a program already built
```

The errors are displayed on stderr. The exit code is 0 on success, 1 if the compilation or the program failed, and 2 if the command is incorrect.

## Features

- **Language**: classes, single inheritance, virtual methods, pattern matching, static types, imports
- **Standard library**: arrays, lists, hash maps, sorting, random numbers, canvas, keyboard, mouse and time, mostly written in the language itself
- **Compiler**: hand-written parser, type checker, and register allocation by linear scan
- **Virtual machine**: 16 general purpose registers, virtual memory with pages, heap, syscalls, and a step-by-step debugger
- **Readable errors**, for the compilation:
  ```
  error: variable 's': expected 'Int', found 'String'
   --> main.cool:3:22
    |
  3 |         var s: Int = "hello";
    |                      ^
  ```
  and for the execution, with the call stack:
  ```
  runtime error: array index 9 is out of bounds (length: 2)
    at Array.get
    at Main.sum
    at Main constructor
  ```

## How it works

```mermaid
flowchart LR
    source["Source<br>.cool"] --> parser[Parser]
    subgraph Compiler
        parser -- AST --> checker[Type checker]
        checker --> codegen[Code generation]
        codegen -- bytecode --> registers[Register allocation]
    end
    registers --> binary["Executable<br>.bin"]
    binary --> cpu[CPU]
    subgraph vm [Virtual machine]
        cpu <--> memory[Virtual memory]
        cpu <--> syscalls[Syscalls]
    end
    syscalls <--> window["Window,<br>keyboard, mouse"]
```

For example, the `area` method of `Square` becomes:

```asm
Square::area:
    sub     sp, 8               ; reserve stack frame
    mov     [sb - 8], r0        ; save callee-based register
    mov     [sb - 12], r1       ; save callee-based register
    mov     r0, [sb]            ; load 'this' base address
    mov     r1, [r0 + 8]
    mov     r0, [sb]            ; load 'this' base address
    fmul    r1, [r0 + 8]
    mov     cr, r1              ; store the return value
    mov     r0, [sb - 8]        ; restore callee-based register
    mov     r1, [sb - 12]       ; restore callee-based register
    add     sp, 8               ; release stack frame
    ret
```

## Documentation

- [Language](docs/language.md): types, operators, imports, and how to write a game
- [Compiler](docs/compiler.md): compilation phases and executable format
- [Virtual machine](docs/virtual-machine.md): registers, memory layout, syscalls, runtime errors and debugger

## Development

```bash
cargo build --workspace               # everything, including the command line
cargo test --workspace                # all the tests, graphics are tested without opening a window
cargo run --release -- draw_simple    # run any sample of integration_tests/resources
```

| Directory | Content |
|---|---|
| [`cli`](cli) | The `gypse` command |
| [`compiler`](compiler) | From the source code to the executable, with the [standard library](compiler/stdlib) |
| [`virtualmachine`](virtualmachine) | Runs the executable |
| [`common`](common) | Executable format shared by the compiler and the virtual machine |
| [`integration_tests`](integration_tests) | Sample programs and their tests |

### Ideas for later

- Garbage collector
- Optimization of the generated bytecode, and better register allocation
- Faster graphics, drawing pixel by pixel is slow
- Strings without syscalls
- Check the values of type `Any` at runtime
- More samples and a richer standard library
- Incremental compilation

## Credits

Inspired by [coollang-2020-fs](https://github.com/mykolav/coollang-2020-fs), a COOL compiler in F#. Gypse generates bytecode for its own virtual machine instead of real assembly, which avoids depending on the operating system and leaves room to explore how a machine works.
