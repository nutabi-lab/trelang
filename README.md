# tre

A small, statically typed, compiled programming language, built for fun. The goal is a compiler written in `tre` itself, and then using the language for real command-line tools.

> **Status:** design stage. There is no working compiler yet, and everything below may change.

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
- Manual memory management with arenas, and no garbage collector
- No null pointers and no exceptions
- Integer overflow and out-of-bounds access stop the program
- Results can't be ignored by accident
- Optional semicolons
- Direct calls to C functions

The first compiler is written in Scala 3. It translates `tre` to C, which clang turns into a native program.

## Roadmap

- [ ] 1. Functions and integers: the program above exits with 42
- [ ] 2. Variables, `if`, loops, type inference, sized integers and clear error messages
- [ ] 3. Structs, pointers, methods, slices, strings, arenas and C calls
- [ ] 4. Tagged unions and `match`
- [ ] 5. Generics and a small standard library: `Option`, `Result`, `List` and `Map`
- [ ] 6. Modules, file I/O and program arguments
- [ ] 7. A few real programs written in `tre`
- [ ] 8. The compiler rewritten in `tre`, able to reproduce itself

## How it's made

The compiler is mostly written by hand. AI agents help with guidance, reviews, tests and build setup; their instructions are in [AGENTS.md](AGENTS.md).

## License

[MIT](LICENSE)
