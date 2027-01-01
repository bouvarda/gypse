# Gypse Virtual machine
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

## Virtual Memory
Each process has its own virtual memory on 32bit address space. The virtual pages are mapped on "physical" pages that are allocated inside the virtual machine.
When loading the binary executable, following sections are created in the process virtual memory:
- The text section: copied from the executable, starts at 0x00000000 address
- The data section: copied from the executable
- The debug section: copied from the executable
- The heap section: starts after above sections, uninitialized data, grows to higher addresses
- The stack section: starts at the max 0xFFFFFFFF address, grows to lower addresses.

### Stack structure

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

### Heap structure

The heap is used for dynamic allocation (new operator), each allocated object has a base address on the head (the object reference) that always starts with a 4-byte identifier, that store the actual object class type (ex: for pattern matching). Then the object data is stored next to the class ID.
The data layout is defined at compile time.

**NOT IMPLEMENTED**: Garbage collector 

## Syscalls
Some system calls are implemented in the virtual machine, ex:
- Heap allocation (used by new operator)
- Exit process, or abort it with an error message (available in Any class)
- Array internal allocation (only in Array class)
- String internal (only in String class)
- Window, keyboard, mouse and time (only in Canvas, Keyboard, Mouse and Time classes)

The window has its own thread, which copies the canvas from the physical memory and updates the state of the keyboard and the mouse read by the syscalls. The sleep syscall interrupts the CPU, like the creation of the canvas: the memory is not locked while the program sleeps.

Without a window (for the tests), the input events come from a script and the time is virtual: it only advances when the program sleeps, so a whole game is executed immediately and always gives the same result.

## Runtime errors
A program is stopped by an array index, an array range or a substring out of bounds, a division by zero, an exhausted heap, or a call to `abort`. The error is displayed on stderr with the methods being executed, the most recent call first:
```
runtime error: array index 9 is out of bounds (length: 2)
  at Array.get
  at Main.sum
  at Main constructor
```
The call stack is found by walking through the stack frames, with the symbols section of the executable. It has no cost while the program is running.

## Debugger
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
