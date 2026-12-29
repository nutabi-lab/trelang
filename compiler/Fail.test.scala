class FailTest extends munit.FunSuite:
  test("fail carries the position and message"):
    val e = intercept[CompileError](failAt(Pos(0, 3, 7), "unknown name x"))
    assertEquals(e.pos, Pos(0, 3, 7))
    assertEquals(formatError("a.tre", e), "a.tre:3:7: error: unknown name x")

// Inside a test suite, `fail` means MUnit's own.
def failAt(pos: Pos, message: String): Unit = fail(pos, message)
