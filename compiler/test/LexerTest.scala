import TokenKind.*

class LexerTest extends munit.FunSuite:
  def kinds(source: String): List[TokenKind] =
    lex(source, 0).map(_.kind).toList

  def texts(source: String): List[String] =
    lex(source, 0).map(_.text).toList

  // Line and column of every token.
  def places(source: String): List[(Int, Int)] =
    lex(source, 0).map(t => (t.position.line, t.position.column)).toList

  // The texts of the tokens that have a newline before them.
  def afterNewline(source: String): List[String] =
    lex(source, 0).filter(_.newlineBefore).map(_.text).toList

  def errorAt(source: String): Pos =
    intercept[CompileError](lex(source, 0)).pos

  def errorMessage(source: String): String =
    intercept[CompileError](lex(source, 0)).getMessage

  test("an empty file is just the end of file"):
    assertEquals(kinds(""), List(Eof))
    assertEquals(texts(""), List(""))
    assertEquals(places(""), List((1, 1)))

  test("symbols"):
    assertEquals(
      kinds("(){},:;+->"),
      List(LeftParen, RightParen, LeftBrace, RightBrace, Comma, Colon,
        Semicolon, Plus, Arrow, Eof)
    )

  test("keywords"):
    assertEquals(kinds("fn return"), List(Fn, Return, Eof))

  test("names may contain keywords, digits and underscores"):
    assertEquals(kinds("fnord returned _x a1 Fn int"),
      List(Name, Name, Name, Name, Name, Name, Eof))
    assertEquals(texts("fnord returned _x a1 Fn int"),
      List("fnord", "returned", "_x", "a1", "Fn", "int", ""))

  test("integers keep their text, however long"):
    assertEquals(kinds("0 42 9223372036854775808"), List(Int, Int, Int, Eof))
    assertEquals(texts("0 42 9223372036854775808"),
      List("0", "42", "9223372036854775808", ""))

  test("tokens need no spaces between them"):
    assertEquals(texts("add(a,1+b)"),
      List("add", "(", "a", ",", "1", "+", "b", ")", ""))

  test("spaces, tabs and carriage returns are skipped"):
    assertEquals(texts(" \ta \r\n b "), List("a", "b", ""))

  test("comments run to the end of the line"):
    assertEquals(texts("a // b c\nd"), List("a", "d", ""))
    assertEquals(texts("// only a comment"), List(""))
    assertEquals(texts("//\n// $ \u00e9\na"), List("a", ""))

  test("positions start at 1 and point at the first character"):
    assertEquals(places("fn main\n  ab +\n\n->"),
      List((1, 1), (1, 4), (2, 3), (2, 6), (4, 1), (4, 3)))

  test("a tab counts as one column"):
    assertEquals(places("\ta"), List((1, 2), (1, 3)))

  test("positions carry the file number"):
    assertEquals(lex("a", 7)(0).position, Pos(7, 1, 1))

  test("newlineBefore marks the first token after a newline"):
    assertEquals(afterNewline("a b\nc d\n\n\ne"), List("c", "e"))

  test("the first token has no newline before it unless the file starts with one"):
    assertEquals(afterNewline("a"), Nil)
    assertEquals(afterNewline("\na"), List("a"))

  test("a comment does not hide the newline after it"):
    assertEquals(afterNewline("a // b\nc"), List("c"))

  test("the end of file can have a newline before it"):
    assertEquals(afterNewline("a\n"), List(""))

  test("unknown characters are errors"):
    assertEquals(errorAt("a\n  $"), Pos(0, 2, 3))

  test("an unknown byte that is not printable ASCII is shown as a number"):
    assertEquals(errorMessage("$"), "unexpected character $")
    assertEquals(errorMessage("\u00c3\u00a9"), "unexpected byte 195")
    assertEquals(errorMessage("\u0000"), "unexpected byte 0")

  test("half of a symbol is an error"):
    assertEquals(errorAt("a - b"), Pos(0, 1, 3))
    assertEquals(errorAt("a / b"), Pos(0, 1, 3))
    assertEquals(errorAt("a -"), Pos(0, 1, 3))
    assertEquals(errorAt("a /"), Pos(0, 1, 3))
