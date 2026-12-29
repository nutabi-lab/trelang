class FailTest extends munit.FunSuite:
  test("fail carries the position and message"):
    val e = intercept[errors.CompileError](errors.fail(errors.Pos(0, 3, 7), "unknown name x"))
    assertEquals(e.pos, errors.Pos(0, 3, 7))
    assertEquals(main.formatError("a.tre", e), "a.tre:3:7: error: unknown name x")
