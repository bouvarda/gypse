# Cool language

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

## Graphics, keyboard and mouse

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

[`snake.cool`](../integration_tests/resources/snake.cool) is a complete game: `cargo run --release -- snake`. Play with the arrow keys or WASD, or by clicking where the snake must go. P or Space pauses the game.

## Imports

`import a.b.Name;` loads the file `a/b/Name.cool`, relatively to the directory of the main source file. The imports starting with `std` are in the standard library, which is embedded in the compiler (ex: `import std.collection.List;`).
A file has the same name as its class. The case must be exact on all the platforms, even on Windows.
