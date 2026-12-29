class CompilerTest extends munit.FunSuite:
  test("dumpAst prints the syntax tree"):
    assertEquals(
      compiler.dumpAst("fn main() -> int { return 1 + 2 + 3 }"),
      "fn main() -> int\n  return ((1 + 2) + 3)\n"
    )

  test("dumpAst does not check names"):
    assertEquals(compiler.dumpAst("fn f() -> int { return x }"), "fn f() -> int\n  return x\n")

  test("dumpIr prints the intermediate representation"):
    assertEquals(
      compiler.dumpIr("fn main() -> int { return 1 + 2 }"),
      "fn main() -> int\nb0:\n  t0: int = 1\n  t1: int = 2\n  t2: int = t0 + t1\n  return t2\n"
    )

  test("dumpIr reports what the checker rejects"):
    intercept[errors.CompileError](compiler.dumpIr("fn main() -> int { return x }"))
