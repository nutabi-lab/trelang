class FailTest extends munit.FunSuite:
  test("fail carries the position and message"):
    val pos = errors.Pos(0, 3, 7, 3, 8)
    val e = intercept[errors.CompileError](errors.fail(pos, "unknown name x"))
    assertEquals(e.pos, pos)
    assertEquals(e.getMessage, "unknown name x")

  test("join goes from the start of the first to the end of the last"):
    assertEquals(errors.join(errors.Pos(4, 1, 2, 1, 5), errors.Pos(4, 3, 6, 5, 9)), errors.Pos(4, 1, 2, 5, 9))

  test("an empty position starts and ends at the same place"):
    assertEquals(errors.emptyPos(4, 2, 3), errors.Pos(4, 2, 3, 2, 3))
