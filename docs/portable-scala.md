# Portable Scala

The Scala compiler will be translated to `tre` by hand. Code that uses only what `tre` will have translates almost line by line; anything else has to be redesigned during the port.

## Style

- Give each file in `compiler/src` its own package, as each `tre` file is a module. Mark everything `private` that no other file needs.
- Order each file top down, with everything public before everything private: public types, public functions, private types, the class, then private helpers. In a class, the entry method comes first and small helpers last.
- Qualify names from other packages: `tree.Expr`, `errors.fail(...)`. Do not import them.
- Use loops, not lambdas (`map`, `filter`, `fold`).
- Use `enum` and one-level `match`. No nested patterns and no other inheritance.
- Use mutable buffers and maps (`ArrayBuffer`, `LinkedHashMap`), not immutable collections.
- Use only `Int`, `Long` or `String` as map keys. Give each distinct type an integer id and compare ids.
- No tuples, default arguments, string interpolation, givens, or `==` on case classes.
- No exceptions, except the one inside `fail`.
- Avoid `+` on strings: `tre` has none. Append to a `StringBuilder`, or keep the joining in one small helper, as `failName` does.

## Where Scala and tre behave differently

| Scala | tre | So |
|---|---|---|
| `String` is UTF-16 | `str` is bytes | Read source as ISO-8859-1, so one character is one byte. `Main` does this |
| `Int` is 32-bit and wraps | `int` is 64-bit and panics | Use `Long` for values from the user's program |
| Objects are shared | Structs are copied | Expect every mutable class to become a pointer |
| Hash map order is unspecified | Insertion order | Use `LinkedHashMap` |
