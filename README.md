# tre

A small, statically typed, compiled programming language, built for fun. The goal is a compiler written in `tre` itself, and then using the language for real command-line tools.

> **Status:** working on milestone 1. The lexer, parser, checker and intermediate representation (IR) are done and the C output is next. There is no working compiler yet, and everything below may change.

## A taste

The first program the compiler needs to handle:

```
fn add(a: int, b: int) -> int {
    return a + b
}

fn main() -> int {
    return add(40, 2)
}
```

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

The first compiler is written in Scala 3. It translates `tre` to C, which clang turns into a native program.

## Roadmap

- [ ] 1. Functions and integers: the program above exits with 42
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
| `make lang` | Run the language tests in `tests/` |
| `make lang T=tests/milestone-1` | Run one milestone's tests |
| `./tre run FILE.tre` | Compile and run a program |

## How it's made

The compiler is mostly written by hand. AI agents help with guidance, reviews, tests and build setup; their instructions are in [AGENTS.md](AGENTS.md).

## License

[MIT](LICENSE)
