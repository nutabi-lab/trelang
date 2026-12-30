# The design of tre

`tre` is a small, statically typed, compiled language, made for fun. The goal is a compiler written in `tre` itself, then using the language for command-line tools, mostly ones that work on text and files.

This document describes the plan. Anything not built yet may change.

**Fixed choices:** static types with inference, a first compiler in Scala 3, no Rust-style ownership, optional semicolons, and nothing in the language that treats `Result` specially (so no `?` operator).

## 1. Shape

- Imperative with functional touches. No inheritance.
- Braces, `name: type`, `fn f(a: int) -> int`. Leaving out `-> T` means `unit`. Function types: `fn(str, str) -> bool`.
- `if`, `match` and blocks are expressions. Assignment is a statement.
- Comments start with `//`.
- Types and enum variants start with a capital letter, except built-in types. Variables and functions do not.
- Declarations may be used before they appear.
- Top-level `let` accepts literals and integer arithmetic only.
- A parameter or variable hides a function with the same name.
- Statements after a `return` are checked, but never run.
- Built-in functions: `print_int(n: int)` prints the number and a newline, until there are strings. `panic(message) -> never` takes a string literal, until there are strings. `exit(code: int) -> never` panics outside 0 to 255, as `main` does. A program may not define a function with a built-in function's name, but a variable may hide it.
- `fn main() -> int`, optionally `fn main(args: []str) -> int`. Returning anything outside 0 to 255 panics.

### Operators

From tightest to loosest. All binary operators are left-associative, except comparisons, which cannot be chained.

| Operators | |
|---|---|
| `f(x)` `xs[i]` `a.b` | postfix |
| `-x` `!x` `*p` `&x` | prefix |
| `*` `/` `%` | |
| `+` `-` | |
| `<<` `>>` | |
| `&` | |
| `^` | |
| `\|` | |
| `==` `!=` `<` `<=` `>` `>=` | |
| `&&` | |
| `\|\|` | |

Bit operators bind tighter than comparisons, unlike in C. `+=` and its relatives are assignments.

## 2. Newlines and blocks

1. Directly inside `(` or `[`, a newline does not end an expression. A `{` makes newlines count again, until its `}`.
2. Elsewhere, a newline ends a complete expression, unless the next line starts with `.`. An expression is not complete after an operator, `=`, `=>` or `,`. `return` is complete on its own, so its value starts on the same line.
3. Between statements, a newline and `;` mean the same. Extra ones are allowed. `else` may start the line after `}`, and the `if` of an `else if` the line after `else`.
4. Struct fields, variants and match arms are separated by a comma or a newline. Parameters and arguments are separated by commas, with none after the last.
5. An opening `{` is on the line of its `fn`, `if`, `else`, `while`, `for` or `match`.
6. A struct literal directly in the head of `if`, `while`, `for` or `match` needs parentheses, unless it is inside `()` or `[]`.
7. A statement may not start with `-` followed by a space.

**Values.** A block's value is its last expression. Statements have type `unit`, as does a block ending in a declaration or assignment. An expression statement whose type is not `unit` or `never` is an error; `let _ = f()` discards explicitly, and declares nothing. `if` without `else` has type `unit`, and so must its body.

## 3. Types and inference

- `int` is 64-bit. Also `u8`, `bool`, `str`, `unit` (value `()`) and `never`. Other integer sizes and floats wait until something needs them.
- No implicit conversions. `int(c)` and `u8(n)` convert, and panic if the value does not fit.
- Overflow and division by zero panic, as do the smallest value `/` or `%` -1, and shifts by a negative amount or by the width or more. `<<` discards the high bits; `>>` on `int` keeps the sign. `wrapping_add` and `wrapping_mul` are functions.
- A string literal is on one line and may contain any byte except control characters. `\0` waits for strings that are more than the message of a `panic`.
- `'a'` is an ASCII-only `u8`. Escapes: `\n \t \r \\ \" \' \0`.
- `never` is the type of `return`, `break`, `continue`, `panic(...)`, `exit(code)` and `while true` without `break`. Joined with `T` it gives `T`. A block containing a `never` statement is `never`. A last expression after that statement is an unused value, so it must be `unit` or `never`. Declarations and assignments are `unit`, and operators and calls keep their own type, even when a part of them is `never`. Functions may declare `-> never`. It cannot be a type argument.
- `if` with an `else` takes the type of the branch that is not `never`. The condition is a `bool`; no other type stands in for one.
- `==` works on integers, `bool`, `str` by content, pointers by address, and enums where no variant has a payload. Everything else is an error.
- Shadowing is allowed in an inner scope, not in the same one.

Function signatures are typed. Bodies are checked locally in two directions, with no unknown types carried between statements:

1. Expected types come from annotations, parameters, return types, fields and assignment targets. They pass down through blocks, `if`, `match`, `return`, and arithmetic and bit operators. A shift passes its type to the left side only; the count is an `int`.
2. A literal takes the expected integer type if it fits, otherwise `int`. A `-` directly before a literal is part of it. `T(literal)` checks the literal as `T`.
3. In comparisons, and in operators with no expected type, the side that is not made only of literals or bare variants is checked first. Its type is the expected type of the other side. The ends of `a..b` work the same way.
4. Generic calls and constructors take type arguments from the expected type, then from the arguments left to right. Anything unresolved is an error.
5. `None` and `[]` without an expected type are errors: write `var best: Option<int> = None`. Otherwise `if` and `match` take the type of the first branch that is not `never`.

### Evaluation order

Strictly left to right. Reading a variable, field or element copies it at that point, so in `x + inc(&x)` the first `x` is the old value. For `xs[i()] = v()`: the slice, the index, the right side, then the bounds check and the store.

## 4. Variables, structs, pointers

- `let` is immutable, `var` mutable; an initialiser is required. Parameters are immutable.
- A name is visible after its own declaration, so in an inner scope `let x = x + 1` reads the outer `x`. Parameters and the top level of the body are one scope.
- A variable cannot be a `never`. `x += v` reads `x`, then evaluates `v`, then stores; a panic is reported at the `+=`.
- Structs are values, copied on assignment. Explicit pointers `*T`, never null. `*p` dereferences.
- A *mutable place* is rooted in a `var`, or reached through a pointer or a slice element. Assignment and `&` need one.
- `.` dereferences one pointer level. A method taking `self: *T` takes the address of its receiver.
- Methods live in `impl` blocks, take `self`, and are dispatched statically. A field and a method may not share a name; `(self.eq)(a, b)` calls a function stored in a field.
- A local has one storage location per function call, also in a loop. `return &local` is rejected.
- Slices `[]T` (pointer and length) are bounds-checked and have `.len`. Elements are always mutable. `xs[a..b]` shares storage. The only slice literal is `[]`.
- `str` is a separate read-only type with `.len`; indexing and `for` give `u8`, and `s[a..b]` gives a `str`. `str_from(arena, bytes)` and going from `str` to `[]u8` copy. UTF-8 is a convention, not checked.

## 5. Memory

- Arenas, passed as ordinary parameters. No garbage collector.
- `arena_new() -> *Arena`, `arena_free(arena)`.
- `new(arena, value) -> *T` and `new_slice(arena, count, fill) -> []T` are special cases in the checker. Memory is never uninitialised. Both panic when memory runs out or `count` is negative.
- Using memory after its arena is freed is possible and not detected. A runtime debug switch helps find it by filling freed arenas with a fixed pattern and never reusing them.

## 6. Control flow, enums, errors

- `while`, `break`, `continue`, `for i in a..b`, `for x in slice`.
- `while` is an expression of type `unit`, and so is its body. `while true` means the literal `true`. Any `break` of that loop, even one that never runs, makes it a `unit` instead of a `never`. A `break` or `continue` in a loop's condition belongs to the loop outside it.
- Tagged unions with exhaustive `match`. Patterns: variants, `_`, names, `A | B`, and integer, character, string and `bool` literals. One level only. Bindings are immutable copies, and are not allowed in `A | B`. An arm after one that matches everything is an error. An assignment may be an arm.
- In patterns a bare variant is looked up in the matched type. In expressions write `Expr.Add(l, r)`; bare `Add(l, r)` works when the expected type is known.
- Types that contain themselves by value are rejected, with the hint to use `*Expr`.
- `Option` and `Result` are ordinary library enums. Errors are passed on with `match`:

  ```
  let text = match read_file(arena, path) {
      Ok(t) => t
      Err(e) => return Err(e)
  }
  ```

  Whether to add a general `let Ok(x) = f() else { ... }`, for any enum, is decided at milestone 7.
- `panic` is for bugs: it prints its position to stderr and exits with 101. No exceptions. A stack overflow is not detected.

## 7. Generics and library

- `fn f<T>(...)` and `impl List<T>`. One copy is generated per concrete type, when reached, with a depth limit.
- No traits before self-hosting; maps take hash and equality functions.
- A generic body is checked once with `T` opaque: it can be copied, stored, passed and returned, nothing else.
- No explicit type arguments in expressions. In types, `>>` splits into two `>`.
- Named functions are values; no capturing closures before self-hosting.
- A prelude is always compiled in: `Option`, `Result`, `List`, `Map`, and a string builder (`add`, `add_int`). No `+` on `str`.
- `List`, `Map`, the string builder and `Arena` are created as pointers, e.g. `list_new(arena) -> *List<T>`, so copies refer to the same object. Do the same for any long-lived mutable struct.
- Never keep a pointer into a `List`: growing it moves the storage.
- `Map` iterates in insertion order.

## 8. Modules

- One file per module. `import lexer` loads `lexer.tre` from the root file's directory.
- Imported names are always qualified: `lexer.Token`, `lexer.next(...)`.
- Declarations are private unless `pub`. Fields are visible wherever their struct is.
- Import cycles are allowed. The whole program is built at once.
- Methods can only be defined in the module that defines the type. Prelude names are reserved. A local variable may not share an imported module's name.

## 9. C interop

- `extern fn` declares a C function written for `tre`, using `tre`'s own types; its name is not prefixed. Declaring C library functions directly is not supported.
- The runtime header fixes the C layout of `str` and slices, and includes no system header that declares functions.
- Wrappers handle null, zero-terminated paths and failures: they return an error code and write through a pointer, e.g. `extern fn rt_read_file(a: *Arena, path: str, out: *str) -> int`.

## 10. The compiler

- Stages: hand-written lexer, recursive descent plus Pratt parser, checker, own intermediate representation (IR), C output, clang. macOS on ARM64 first.
- The IR has temporaries, basic blocks and jumps, no SSA, so assembly output can come later.
- The compiler prints C to stdout; the `tre` script runs clang.
- Every position covers a range: a file number, and the line and byte column where it starts and where it ends, counted from 1. The end is the first character after it. An expression's position covers all of it, with its parentheses; binary operators and prefix `-` also keep their own, for panics.
- It stops at the first error, printed as `path:line:column: error: message`, then the source line with `^` under the wrong part. If that part goes on to another line, the `^` stop at the end of the first, before any comment. An empty range, such as the end of the file, has no source line. One function, `fail(pos, message) -> never`, does this.
- `--dump-ast` and `--dump-ir` print the syntax tree and the IR instead of C. `--dump-tokens` is to be added well before the port, so it can be compared stage by stage.
- Output is deterministic.
- The Scala code follows [portable-scala.md](portable-scala.md).

Generated C:

- checked arithmetic through `__builtin_*_overflow` with the exact result type; explicit checks for division, remainder and shifts; `<<` as `(int64_t)((uint64_t)x << n)`
- one side effect per statement; `&&` and `||` become branches
- temporaries declared at the top of the function
- structs forward-declared, then sorted by by-value containment
- `tre_` before every name from the program and `rt_` for the runtime; instances and locals numbered
- file paths and messages in panics written with octal escapes for `"`, `\`, `?` and everything outside printable ASCII; an unescaped `??/` would be a backslash in C11
- `INT64_MIN` for the smallest `int`; `bool`, `unit` and `never` stored as one byte
- `#line` directives, once panics inside the prelude need them

## 11. Milestones

| | Contents |
|---|---|
| 1 | Functions, `int` literals, parameters, calls, `+`, `return`, comments: `add(40, 2)` exits with 42 |
| 2a | Variables, assignment, `if`, `while`, blocks, `unit`/`never`, all operators, `print_int`, `panic`, `exit` |
| 2b | `u8`, literal rules, conversions, top-level `let`, full error format |
| 3a | Structs, pointers, methods |
| 3b | Slices, `str`, `for` |
| 3c | Arenas, `new`, `new_slice`, `extern fn` |
| 4 | Enums, `match` |
| 5 | Functions as values, generics, the prelude |
| 6 | Modules, file I/O, program arguments |
| 7 | Two or three real programs, one a lexer or JSON parser; fix what hurts |
| 8 | Port. The Scala compiler builds tre1, tre1 builds tre2, and both emit identical C. Keep a generated C copy so Scala is no longer needed |
