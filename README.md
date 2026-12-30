# tre

A small, statically typed, compiled programming language, built for fun. The goal is a compiler written in `tre` itself, and then using the language for real command-line tools.

> **Status:** milestone 1 and the first half of milestone 2 are done: the compiler builds programs made of functions, variables, blocks, `if`, `while`, `bool`, and `int` with all its operators. Everything below may change.

## A taste

The first program the compiler could handle:

```
fn add(a: int, b: int) -> int {
    return a + b
}

fn main() -> int {
    return add(40, 2)
}
```

Save it as `add.tre` and run it:

```sh
./tre run add.tre
echo $?    # 42
```

`main` returns the exit code, from 0 to 255. Newer parts of the language are variables, `if`, loops, and `print_int`, the only way to print so far. Blocks and `if` have values, so the last expression of a function is its result:

```
fn factorial(n: int) -> int {
    if n < 0 { panic("negative") }
    var result = 1
    var i = 2
    while i <= n {
        result *= i
        i += 1
    }
    result
}

fn main() -> int {
    print_int(factorial(10))    // 3628800
    0
}
```

Mistakes in the source are reported with their position:

```
add.tre:6:12: error: undefined name: ad
    return ad(40, 2)
           ^^
```

A program that goes wrong while running, for example because a sum does not fit in 64 bits, stops with exit code 101:

```
add.tre:2:14: panic: integer overflow
```

A program can stop itself in the same way with `panic("message")`, or end with a code of its own with `exit(code)`.

## Planned design

- Static types, with inference inside function bodies
- Structs, tagged unions and exhaustive `match`
- Generics
- Manual memory management with arenas, and no garbage collector. Using memory after its arena is freed is possible and not detected
- No null pointers and no exceptions
- Integer overflow and out-of-bounds access stop the program
- Results can't be ignored by accident
- Optional semicolons
- Calls to C through small wrapper functions

The full plan is in [docs/design.md](docs/design.md).

## How it works

The first compiler is written in Scala 3. It translates `tre` to C, which clang turns into a native program. Each stage is one file in [compiler/src](compiler/src):

| Stage | |
|---|---|
| `Lexer.scala` | Splits the source into tokens |
| `Parser.scala` | Builds the syntax tree |
| `Checker.scala` | Checks names and types, and builds the typed tree |
| `Lower.scala` | Flattens the typed tree into the intermediate representation (IR): simple numbered steps |
| `CGen.scala` | Prints the IR as C |

The C is compiled together with a small runtime in [runtime](runtime). To read it, run `build/trec FILE.tre`. `build/trec --dump-ast FILE.tre` prints the syntax tree instead, and `--dump-ir` prints the IR.

## Roadmap

- [x] 1. Functions and integers: the program above exits with 42
- [ ] 2. Variables, `if`, loops, type inference and clear error messages
- [ ] 3. Structs, pointers, methods, slices, strings, arenas and C calls
- [ ] 4. Tagged unions and `match`
- [ ] 5. Generics and a small standard library: `Option`, `Result`, `List` and `Map`
- [ ] 6. Modules, file I/O and program arguments
- [ ] 7. A few real programs written in `tre`
- [ ] 8. The compiler rewritten in `tre`, able to reproduce itself

## Development

You need macOS, [Scala CLI](https://scala-cli.virtuslab.org), Python 3 and clang.

| Command | |
|---|---|
| `make` | Build the compiler |
| `make unit` | Test the Scala code |
| `make lang` | Run the language tests in `tests/`: small programs with the expected result in a comment |
| `make lang T=tests/milestone-1` | Run one milestone's tests |
| `./tre run FILE.tre` | Compile and run a program |
| `./tre build FILE.tre [OUTPUT]` | Compile a program to an executable |

## How it's made

The compiler is mostly written by hand. AI agents help with guidance, reviews, tests and build setup; their instructions are in [AGENTS.md](AGENTS.md).

## License

[MIT](LICENSE)
