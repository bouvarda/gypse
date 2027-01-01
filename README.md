# gypse
Pseudo Compiler and Virtual Machine for experimental Cool-like toy language

It compiles a custom version of the Cool lang into a custom bytecode, to be executed by a custom virtual machine, 100% Rust.
It was inspired from this project: https://github.com/mykolav/coollang-2020-fs, with some differences: 
- choice to not generate real assembly and rather pseudo-bytecode with simple virtual machine (that has no voluntary concepts of OOP) to limit real-world issues with OS compatibility on generated code etc
-  explore some virtual machine concepts (virtual memory, syscalls, etc).

It is composed of:
- The gypse compiler: Compile program written in COOL language into custom bytecode
- The gypse virtual machine: Execute the compiled bytecode
- The `gypse` command line, to compile and run programs
- [common package shared between compiler and virtualmachine]
- [integration tests package]

#### Why?
Discover Rust, and learn about pseudo-bytecode compilation of an high-level simple language inspired from COOL. Not intended to be used or useful, just for fun.

## Cool language

The COOL language is derived from https://web.archive.org/web/20210823043833/http://www.cs.uwm.edu/classes/cs654/handout/cool-manual.pdf.
In this project only a subset is implemented:
- Inheritance (single) and polymorphism (virtual dispatch)
- Pattern matching
- If-else expressions that may return a value
- File imports

Operator precedence, from the tightest to the loosest: unary `!` `-`, then `*` `/`, `+` `-`, `<<` `>>`, `&`, `^`, `|`, `<` `<=` `>` `>=`, `==` `!=`, `&&`, `||`, `=`.
Binary operators are left-associative, except `=`. Unlike C, bitwise operators bind tighter than comparisons.

An Int is automatically converted when it is mixed with a Float, or used where a Float is expected.

A child class inherits the fields of its parent. If it declares a field with the same name, both share the same value.

String literals support the escape sequences `\n`, `\t`, `\r`, `\"` and `\\`.

There are different types available:
- Primitive types (4-bytes words): Int, Bool
- Standard lib types that rely on syscalls: Any, String, Array
- Standard lib "pure" types: List, Tuple, Hashmap
- User-defined class types from the program

A very simple standard library is provided with the compiler, it contains common data structures: array, list, hashmap, plus some helpers (ex: quicksort).

### Graphics, keyboard and mouse

A program opens a window by creating a `Canvas`. These classes of the standard library are enough to write a game:
- `std.graphics.Canvas`: `put_pixel`, `fill_rect`, and `is_open`, which is false once the user has closed the window (or pressed Escape)
- `std.input.Keyboard`: `is_down(key)` for a key being held, `next_key()` to read the pressed keys one by one (0 if there are no more)
- `std.input.Mouse`: `x()`, `y()`, `is_down(button)`, and `was_clicked(button)` which is true once per click
- `std.utils.Time`: `now()` and `sleep(milliseconds)`
- `std.utils.Random`: `next(max)`

```cool
import std.graphics.Canvas;
import std.graphics.RGB;
import std.input.Keyboard;
import std.utils.Time;

class Main() {
    {
        var canvas: Canvas = new Canvas(400, 300);
        var keyboard: Keyboard = new Keyboard();
        var time: Time = new Time();
        var color: RGB = new RGB(255, 200, 0);
        var x: Int = 0;
        while (canvas.is_open()) {
            if (keyboard.is_down(keyboard.RIGHT)) { x = x + 1; };
            canvas.fill_rect(x, 140, 20, 20, color);
            time.sleep(10);
        };
    };
}
```
The window displays the canvas 60 times per second, even in the middle of a drawing: to avoid flickering, draw only what has changed. Create the objects such as colors before the main loop, as the memory is never freed.

`integration_tests/resources/snake.cool` is a complete game: `cargo run --release -- snake`. Play with the arrow keys or WASD, or by clicking where the snake must go. P or Space pauses the game.

### Command line

Install the `gypse` command with `cargo install --path cli`, or replace `gypse` by `cargo run --release -p gypse --` in the commands below. It works from any directory:
```bash
gypse run program.cool              # compile and run, without creating any file
gypse build program.cool            # create program.bin, and its readable bytecode program.asm
gypse build program.cool -o output  # create output and output.asm
gypse run program.bin               # run a program already built
```
The errors are displayed on stderr. The exit code is 0 on success, 1 if the compilation or the program failed, and 2 if the command is incorrect.

### Imports

`import a.b.Name;` loads the file `a/b/Name.cool`, relatively to the directory of the main source file. The imports starting with `std` are in the standard library, which is embedded in the compiler (ex: `import std.collection.List;`).
A file has the same name as its class. The case must be exact on all the platforms, even on Windows.

### Run the samples

Sample programs are in `integration_tests/resources`. From the project root:
```bash
cargo build --workspace               # everything, including the command line
cargo run --release                   # mandelbrot
cargo run --release -- snake          # a game, with the keyboard or the mouse
cargo run --release -- draw_simple    # any other sample
cargo test --workspace                # all the tests, graphics are tested without opening a window
```

## Gypse Compiler

The compiler takes as input source files in the COOL language and produce a binary executable for the Gypse virtual machine.

### Phase 1: Parsing
The COOL source code is parsed into an Abstract Syntax Tree, using the COOL grammar rules. Some syntax de-sugar can be performed to simplify the AST (ex: class constructor is generated).
The "imports" referenced by the main source file are also parsed recursively. The implicit imports on std.Any and std.String are explicitly added.

### Phase 2: Semantic check
The types of the whole program are verified before the code generation: declarations, assignments, operators, conditions, method calls and returned values. All the errors are reported with their location:
```
error: variable 's': expected 'Int', found 'String'
 --> main.cool:3:22
  |
3 |         var s: Int = "hello";
  |                      ^
```
A syntax error stops the compilation immediately, only the first one is reported.

Main rules:
- An Int can be used as a Float, a child class as its parent, and `null` as any class.
- The type of an if-else or a match is the common type of its branches. It has no value if one of the branches has none.
- Any accepts all values. There are no generics, so a value of type Any (ex: `array.get(0)`) can also be used where another type is expected, **without any check**. It must be assigned to a variable with the right type before using operators or methods on it.
- A method overriding a virtual one must have the same argument types.
- Int, Float, Bool and String values do not hold their type at runtime, they cannot be used in a match.

### Phase 3: Bytecode generation
Pseudo-assembly bytecode is generated by traversing the AST (single pass) on each method.
In this internal representation (IR) unlimited virtual registers are used.

#### Text section
The code is generated in the text section, it consists of a flat sequence of all methods of all imported classes, the main entry point method symbol is referenced in the header section.

#### Data section
- The Main object is allocated in the data section, this is the only object statically allocated (others are dynamically allocated on heap).
- Every hardcoded string is added to the data section.
- Every imported class VTABLE is allocated in the data section, it consists of:
    - A 4-byte pointer to the parent vtable (if different from "Any" root class), the address of this pointer will be used to determine at runtime the dynamic type of the object (using pattern matching)
    - For each virtual method: a 4-byte pointer to the virtual method address, relatively to the text section

### Phase 4: Register allocation
Replace the virtual registers (unlimited) by physical registers (limited to 16) using a linear scan: compute the live interval of each virtual register (extended over the loops it crosses), reuse the physical registers that are no longer alive, and spill the longest intervals on the stack when no more are available.

### Phase 5: Optimization
**NOT IMPLEMENTED**: Optimize the IR bytecode, ex:
 - simplify instructions (re-use existing registers, etc)
 - remove dead code
 - constant propagation
 - etc

### Phase 6: Executable generation
Generate a binary executable from the IR bytecode, with an header:
```rust
#[repr(C)]
struct ExecutableHeader {
    magic: [u8; 4],
    version: u8,
    flags: u8,
    entry: u32,
    data_header: SectionHeader,
    text_header: SectionHeader,
    debug_header: SectionHeader,
    symbols_header: SectionHeader,
}

#[repr(C)]
struct SectionHeader {
    offset: u32,
    size: u32,
}
```
And for each section defined in the header binary data follows in this order:
- The data section: contains all static data, both initialized data (ex: string constants), and non-initialized data (the Main object that is statically allocated)
- The text section: contain the bytecode instructions, where each instruction is encoded this way:
  - [Optional, when debug is enabled] The address of the debug symbol in the debug section (4-bytes)
  - Instruction opcode (1-byte): 256 opcode max, currently ~30 opcode used.
  - Instruction flags (1-byte): [bits 0 to 1]: word size, [bits 2 to 3]: immediate flags, [bits 4 to 5]: address flags, [bit 6 to 7]: reserved
  - For each operand of the instruction (0, 1, or 2 operands):
    - If the operand is an immediate value: 1 (B), 2 (W), or 4 (L) bytes
    - If the operand is a data access (label):
      - 1-byte value to indicate the section type (mostly data section)
      - 4-bytes address relative to the section specified
    - If the operand is a register-based memory access:
      - 1-byte flags: the register code (3 bits), deref flag (1 bit), offset flag (1 bit), scale flag (1 bit) 
      - If offset flag is on: offset value (2-bytes)
      - If scale flag is on: scale value (compressed on 3-bits, can be either 1, 2, 4 or 8), scale register code (3 bits)
- The debug section: contains the bytecode source map for step-by-step debugger
- The symbols section: always present, it is used to display the runtime errors. For each method, in the order of the text section: its address (4 bytes), its number of arguments without "this" (4 bytes), and its name (null-terminated)

## Gypse Virtual machine
It has the following properties:
- 32 bit architecture
- Little-endian
- Registers:
  - 16 general purpose registers (GP0 to GP15)
  - IP (instruction pointer)
  - SP (stack pointer)
  - SB (stack base pointer)
  - CR (call return value, short lived register)
  - FLAGS (the arithmetic flags for jump conditions),

### Virtual Memory
Each process has its own virtual memory on 32bit address space. The virtual pages are mapped on "physical" pages that are allocated inside the virtual machine.
When loading the binary executable, following sections are created in the process virtual memory:
- The text section: copied from the executable, starts at 0x00000000 address
- The data section: copied from the executable
- The debug section: copied from the executable
- The heap section: starts after above sections, uninitialized data, grows to higher addresses
- The stack section: starts at the max 0xFFFFFFFF address, grows to lower addresses.

#### Stack structure

The register SB points to the stack base, and the register SP points to the last element of the stack.
The stack frames are pushed to the bottom (lower addresses). Each stack frame consist of:

| Stack frame      | Register       | Address |
|------------------|----------------|---------|
| Previous SB      |                | High    |
| Argument N       | SB + 4*N       |         |
| ...              | ...            |         |
| Argument 1       | SB + 4         |         |
| "this" pointer   | SB             | Base    |
| "return" pointer |                |         |
| Saved registers  | SB - 8         |         |
| Spilled registers| ...            |         |
| Local var 1      | ...            |         |
| ...              | ...            |         |
| Local var N      | SP             | Low     |

#### Heap structure

The heap is used for dynamic allocation (new operator), each allocated object has a base address on the head (the object reference) that always starts with a 4-byte identifier, that store the actual object class type (ex: for pattern matching). Then the object data is stored next to the class ID.
The data layout is defined at compile time.

**NOT IMPLEMENTED**: Garbage collector 

### Syscalls
Some system calls are implemented in the virtual machine, ex:
- Heap allocation (used by new operator)
- Exit process, or abort it with an error message (available in Any class)
- Array internal allocation (only in Array class)
- String internal (only in String class)
- Window, keyboard, mouse and time (only in Canvas, Keyboard, Mouse and Time classes)

The window has its own thread, which copies the canvas from the physical memory and updates the state of the keyboard and the mouse read by the syscalls. The sleep syscall interrupts the CPU, like the creation of the canvas: the memory is not locked while the program sleeps.

Without a window (for the tests), the input events come from a script and the time is virtual: it only advances when the program sleeps, so a whole game is executed immediately and always gives the same result.

### Runtime errors
A program is stopped by an array index, an array range or a substring out of bounds, a division by zero, an exhausted heap, or a call to `abort`. The error is displayed on stderr with the methods being executed, the most recent call first:
```
runtime error: array index 9 is out of bounds (length: 2)
  at Array.get
  at Main.sum
  at Main constructor
```
The call stack is found by walking through the stack frames, with the symbols section of the executable. It has no cost while the program is running.

### Debugger
When the executable is compiled with debug mode, the virtual machine can stop on breakpoints and allow to do step-by-step debugging, and allow to display heap, stack, and register information.

Available commands:
- next: go to next instruction,
- step N: step forward N instructions
- reg: display the register values
- stack: display the stack content
- heap: display the heap content
- data: display the data section content
- mem N: display the 4-byte word at N address
- resume: continue the execution until next breakpoint
- exit: terminate the process

## ideas for TODO

- improve register allocation and optimize generated bytecode
- improve graphics perf (per-pixel copy is so slow)
- cool string handling (remove string syscalls)
- check the values of type Any at runtime
- garbage collector
- enrich standard lib and code samples
- incremental compilation
- ...