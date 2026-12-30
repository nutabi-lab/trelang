class ReportTest extends munit.FunSuite:
  def report(source: String, pos: errors.Pos): String =
    reporter.formatError("a.tre", source, intercept[errors.CompileError](errors.fail(pos, "wrong")))

  // A position on one line, from column to endColumn.
  def at(line: Int, column: Int, endColumn: Int): errors.Pos = errors.Pos(0, line, column, line, endColumn)

  test("an error shows its line, with ^ under the wrong part"):
    assertEquals(report("one\n  let x = a + b\nthree\n", at(2, 11, 16)),
      "a.tre:2:11: error: wrong\n  let x = a + b\n          ^^^^^")

  test("the first line, and a last line without a newline"):
    assertEquals(report("ab c\n", at(1, 1, 3)), "a.tre:1:1: error: wrong\nab c\n^^")
    assertEquals(report("one\nab c", at(2, 4, 5)), "a.tre:2:4: error: wrong\nab c\n   ^")

  test("a part that goes on to another line is marked to the end of its first line"):
    assertEquals(report("x = {\n  1\n}\n", errors.Pos(0, 1, 5, 3, 2)), "a.tre:1:5: error: wrong\nx = {\n    ^")
    assertEquals(report("f(1,\n2)", errors.Pos(0, 1, 1, 2, 3)), "a.tre:1:1: error: wrong\nf(1,\n^^^^")
    // It ends in the column where it starts.
    assertEquals(report("{\n}", errors.Pos(0, 1, 1, 2, 1)), "a.tre:1:1: error: wrong\n{\n^")

  // The marks of a range from column 1 of line 1 to the end of line 2, which is a }.
  def marks(firstLine: String): String =
    val lines = report(firstLine + "\n}", errors.Pos(0, 1, 1, 2, 2)).split("\n", -1)
    assertEquals(lines(1), firstLine)
    lines(2)

  test("spaces and a comment after a part that goes on are not marked"):
    assertEquals(marks("if a {"), "^^^^^^")
    assertEquals(marks("if a {  "), "^^^^^^")
    assertEquals(marks("if a { // why"), "^^^^^^")
    assertEquals(marks("if a {// why // not"), "^^^^^^")
    assertEquals(marks("if a {\t// \"why"), "^^^^^^")
    assertEquals(marks("a / b /"), "^^^^^^^")

  test("a // inside a string is not a comment"):
    assertEquals(marks("f(\"//\") + // x"), "^^^^^^^^^")
    assertEquals(marks("f(\"\\\"//\") +"), "^" * 11)
    assertEquals(marks("f(\"\\\\\") + // \""), "^" * 9)

  test("a part on one line is marked up to its end, whatever follows"):
    assertEquals(report("a + b // c", at(1, 1, 6)), "a.tre:1:1: error: wrong\na + b // c\n^^^^^")

  test("an empty range shows no line"):
    assertEquals(report("ab\n", at(2, 1, 1)), "a.tre:2:1: error: wrong")
    assertEquals(report("ab\n", at(1, 1, 1)), "a.tre:1:1: error: wrong")

  test("tabs before the wrong part are kept, so the ^ line up"):
    assertEquals(report("\t\tab c", at(1, 6, 7)), "a.tre:1:6: error: wrong\n\t\tab c\n\t\t   ^")

  // The source has one character per byte: é is C3 A9.
  test("a character of several bytes counts once"):
    assertEquals(report("\u00c3\u00a9 ab", at(1, 4, 6)), "a.tre:1:4: error: wrong\n\u00c3\u00a9 ab\n  ^^")
    assertEquals(report("a \u00c3\u00a9\u00c3\u00a9 b", at(1, 3, 7)),
      "a.tre:1:3: error: wrong\na \u00c3\u00a9\u00c3\u00a9 b\n  ^^")

  // The first and the last continuation byte, 80 and BF: À is C3 80 and ÿ is C3 BF.
  test("every continuation byte is left out"):
    assertEquals(report("\u00c3\u0080\u00c3\u00bf a", at(1, 6, 7)),
      "a.tre:1:6: error: wrong\n\u00c3\u0080\u00c3\u00bf a\n   ^")

  test("there is always at least one ^"):
    assertEquals(report("a \u00a9", at(1, 3, 4)), "a.tre:1:3: error: wrong\na \u00a9\n  ^")

  test("a line that ends in \\r\\n is shown without the \\r"):
    assertEquals(report("ab\r\ncd", at(1, 1, 3)), "a.tre:1:1: error: wrong\nab\n^^")

  // They could change the terminal's colors or move its cursor.
  test("other control characters are shown as spaces"):
    assertEquals(report("a\u001bb\u007f\rc", at(1, 2, 3)), "a.tre:1:2: error: wrong\na b  c\n ^")
