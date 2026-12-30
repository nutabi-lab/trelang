class LexerTest extends munit.FunSuite:
  def kinds(source: String): List[lexer.TokenKind] =
    lexer.lex(source, 0).map(_.kind).toList

  def texts(source: String): List[String] =
    lexer.lex(source, 0).map(_.text).toList

  // Line and column of every token.
  def places(source: String): List[(Int, Int)] =
    lexer.lex(source, 0).map(t => (t.position.line, t.position.column)).toList

  // The texts of the tokens that have a newline before them.
  def afterNewline(source: String): List[String] =
    lexer.lex(source, 0).filter(_.newlineBefore).map(_.text).toList

  def errorPos(source: String): errors.Pos =
    intercept[errors.CompileError](lexer.lex(source, 0)).pos

  def errorAt(source: String): (Int, Int) =
    val pos = errorPos(source)
    (pos.line, pos.column)

  // Line and column of the first character after the error.
  def errorEnd(source: String): (Int, Int) =
    val pos = errorPos(source)
    (pos.endLine, pos.endColumn)

  def errorMessage(source: String): String =
    intercept[errors.CompileError](lexer.lex(source, 0)).getMessage

  test("an empty file is just the end of file"):
    assertEquals(kinds(""), List(lexer.TokenKind.Eof))
    assertEquals(texts(""), List(""))
    assertEquals(places(""), List((1, 1)))

  test("symbols"):
    assertEquals(
      kinds("(){},:;+->"),
      List(
        lexer.TokenKind.LeftParen, lexer.TokenKind.RightParen,
        lexer.TokenKind.LeftBrace, lexer.TokenKind.RightBrace,
        lexer.TokenKind.Comma, lexer.TokenKind.Colon,
        lexer.TokenKind.Semicolon, lexer.TokenKind.Plus,
        lexer.TokenKind.Arrow, lexer.TokenKind.Eof
      )
    )

  test("operators"):
    assertEquals(
      kinds("+ - * / % << >> & ^ |"),
      List(
        lexer.TokenKind.Plus, lexer.TokenKind.Minus,
        lexer.TokenKind.Star, lexer.TokenKind.Slash, lexer.TokenKind.Percent,
        lexer.TokenKind.LeftShift, lexer.TokenKind.RightShift,
        lexer.TokenKind.Ampersand, lexer.TokenKind.Caret, lexer.TokenKind.Pipe,
        lexer.TokenKind.Eof
      )
    )
    assertEquals(texts("+ - * / % << >> & ^ |"),
      List("+", "-", "*", "/", "%", "<<", ">>", "&", "^", "|", ""))

  test("operators need no spaces around them"):
    assertEquals(texts("a-1*b/c%d<<e>>f&g^h|i"),
      List("a", "-", "1", "*", "b", "/", "c", "%", "d", "<<", "e", ">>", "f",
        "&", "g", "^", "h", "|", "i", ""))

  test("comparisons and logical operators"):
    val source = "== != < <= > >= ! && ||"
    assertEquals(
      kinds(source),
      List(
        lexer.TokenKind.EqualEqual, lexer.TokenKind.BangEqual,
        lexer.TokenKind.Less, lexer.TokenKind.LessEqual,
        lexer.TokenKind.Greater, lexer.TokenKind.GreaterEqual,
        lexer.TokenKind.Bang, lexer.TokenKind.AmpersandAmpersand, lexer.TokenKind.PipePipe,
        lexer.TokenKind.Eof
      )
    )
    assertEquals(texts(source), List("==", "!=", "<", "<=", ">", ">=", "!", "&&", "||", ""))

  test("the longest symbol wins"):
    assertEquals(texts("a<<=b<<c<=d<e"), List("a", "<<=", "b", "<<", "c", "<=", "d", "<", "e", ""))
    assertEquals(texts("a>>=b>>c>=d>e"), List("a", ">>=", "b", ">>", "c", ">=", "d", ">", "e", ""))
    assertEquals(texts("a===b!==c"), List("a", "==", "=", "b", "!=", "=", "c", ""))
    assertEquals(texts("a&&&b|||c"), List("a", "&&", "&", "b", "||", "|", "c", ""))
    assertEquals(texts("a<<<b>>>c"), List("a", "<<", "<", "b", ">>", ">", "c", ""))
    assertEquals(texts("a&&=b"), List("a", "&&", "=", "b", ""))
    assertEquals(texts("a<-1>-1!!b"), List("a", "<", "-", "1", ">", "-", "1", "!", "!", "b", ""))

  test("a space splits a symbol"):
    assertEquals(texts("< < = & & ! = | |"), List("<", "<", "=", "&", "&", "!", "=", "|", "|", ""))

  test("any symbol can end the file"):
    for symbol <- List("=", "==", "!", "!=", "<", "<=", "<<", ">", ">=", ">>", "&", "&&", "|", "||") do
      assertEquals(texts("a " + symbol), List("a", symbol, ""))

  test("assignment operators"):
    val source = "= += -= *= /= %= <<= >>= &= ^= |="
    assertEquals(
      kinds(source),
      List(
        lexer.TokenKind.Equal,
        lexer.TokenKind.PlusEqual, lexer.TokenKind.MinusEqual,
        lexer.TokenKind.StarEqual, lexer.TokenKind.SlashEqual, lexer.TokenKind.PercentEqual,
        lexer.TokenKind.LeftShiftEqual, lexer.TokenKind.RightShiftEqual,
        lexer.TokenKind.AmpersandEqual, lexer.TokenKind.CaretEqual, lexer.TokenKind.PipeEqual,
        lexer.TokenKind.Eof
      )
    )
    assertEquals(texts(source),
      List("=", "+=", "-=", "*=", "/=", "%=", "<<=", ">>=", "&=", "^=", "|=", ""))

  test("assignment operators need no spaces around them"):
    assertEquals(texts("a=1;b+=2;c<<=-3"),
      List("a", "=", "1", ";", "b", "+=", "2", ";", "c", "<<=", "-", "3", ""))

  test("an operator joins only an = directly after it"):
    assertEquals(texts("a + = b"), List("a", "+", "=", "b", ""))
    assertEquals(texts("a << = b"), List("a", "<<", "=", "b", ""))
    assertEquals(texts("a +\n= b"), List("a", "+", "=", "b", ""))

  test("an assignment operator can end the file"):
    assertEquals(texts("a ="), List("a", "=", ""))
    assertEquals(texts("a +="), List("a", "+=", ""))
    assertEquals(texts("a <<="), List("a", "<<=", ""))

  test("the token after an assignment operator has the right position"):
    assertEquals(places("a<<=b +=c"), List((1, 1), (1, 2), (1, 5), (1, 7), (1, 9), (1, 10)))

  test("- is an arrow only directly before >"):
    assertEquals(kinds("->"), List(lexer.TokenKind.Arrow, lexer.TokenKind.Eof))
    assertEquals(kinds("-->"), List(lexer.TokenKind.Minus, lexer.TokenKind.Arrow, lexer.TokenKind.Eof))
    assertEquals(kinds("-"), List(lexer.TokenKind.Minus, lexer.TokenKind.Eof))

  test("a minus sign is not part of the number"):
    assertEquals(texts("-1"), List("-", "1", ""))

  test("/ is a comment only directly before another /"):
    assertEquals(texts("a / / b"), List("a", "/", "/", "b", ""))
    assertEquals(texts("a /// b"), List("a", ""))
    assertEquals(texts("a /"), List("a", "/", ""))
    assertEquals(texts("a //= b"), List("a", ""))

  test("the token after a two-character operator has the right position"):
    assertEquals(places("a<<b >>c"), List((1, 1), (1, 2), (1, 4), (1, 6), (1, 8), (1, 9)))

  test("keywords"):
    assertEquals(
      kinds("fn return let var if else true false while break continue"),
      List(
        lexer.TokenKind.Fn, lexer.TokenKind.Return,
        lexer.TokenKind.Let, lexer.TokenKind.Var,
        lexer.TokenKind.If, lexer.TokenKind.Else,
        lexer.TokenKind.True, lexer.TokenKind.False,
        lexer.TokenKind.While, lexer.TokenKind.Break, lexer.TokenKind.Continue,
        lexer.TokenKind.Eof
      )
    )

  test("_ is a token of its own only when it stands alone"):
    assertEquals(
      kinds("_ _x __ _1 x_"),
      List(
        lexer.TokenKind.Underscore, lexer.TokenKind.Name, lexer.TokenKind.Name,
        lexer.TokenKind.Name, lexer.TokenKind.Name, lexer.TokenKind.Eof
      )
    )
    assertEquals(texts("_ _x"), List("_", "_x", ""))

  test("names may contain keywords, digits and underscores"):
    assertEquals(
      kinds("fnord returned letter variable _x a1 Fn int"),
      List(
        lexer.TokenKind.Name, lexer.TokenKind.Name, lexer.TokenKind.Name, lexer.TokenKind.Name, lexer.TokenKind.Name,
        lexer.TokenKind.Name, lexer.TokenKind.Name, lexer.TokenKind.Name,
        lexer.TokenKind.Eof
      )
    )
    assertEquals(texts("fnord returned letter variable _x a1 Fn int"),
      List("fnord", "returned", "letter", "variable", "_x", "a1", "Fn", "int", ""))

  test("integers keep their text, however long"):
    assertEquals(
      kinds("0 42 9223372036854775808"),
      List(
        lexer.TokenKind.Int, lexer.TokenKind.Int, lexer.TokenKind.Int, lexer.TokenKind.Eof
      )
    )
    assertEquals(texts("0 42 9223372036854775808"),
      List("0", "42", "9223372036854775808", ""))

  test("strings hold their value"):
    assertEquals(kinds("\"a b\""), List(lexer.TokenKind.String, lexer.TokenKind.Eof))
    assertEquals(texts("\"a b\" \"\"x"), List("a b", "", "x", ""))
    assertEquals(texts("\"// no comment\""), List("// no comment", ""))

  test("escapes in strings"):
    assertEquals(texts("\"\\n\\t\\r\\\\\\\"\\'\""), List("\n\t\r\\\"'", ""))
    assertEquals(texts("\"a\\\\n\""), List("a\\n", ""))
    assertEquals(texts("\"it's\""), List("it's", ""))

  test("a string may contain bytes outside ASCII"):
    assertEquals(texts("\"caf\u00c3\u00a9\""), List("caf\u00c3\u00a9", ""))

  test("unknown escapes are errors at the backslash"):
    assertEquals(errorAt("\"ab\\x\""), (1, 4))
    assertEquals(errorAt("\"\\0\""), (1, 2))
    assertEquals(errorMessage("\"\\0\""), "unknown escape")

  test("a string that is not closed is an error at its start"):
    assertEquals(errorAt("a \"bc"), (1, 3))
    assertEquals(errorAt("a \"bc\n\""), (1, 3))
    assertEquals(errorAt("\"\\\""), (1, 1))
    assertEquals(errorAt("\"\\"), (1, 1))
    assertEquals(errorAt("\"a\\\n\""), (1, 1))
    assertEquals(errorMessage("\"a"), "string is not closed")
    assertEquals(errorMessage("\"a\r\n"), "string is not closed")
    assertEquals(errorMessage("\"a\rb\""), "control character in a string")

  test("control characters in a string are errors"):
    assertEquals(errorAt("\"a\tb\""), (1, 3))
    assertEquals(errorAt("\"a\u007f\""), (1, 3))
    assertEquals(errorAt("\"a\u001f\""), (1, 3))
    assertEquals(errorMessage("\"\t\""), "control character in a string")

  test("the token after a string has the right position"):
    assertEquals(places("\"a\\n\" b"), List((1, 1), (1, 7), (1, 8)))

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
    assertEquals(lexer.lex("a", 7)(0).position, errors.Pos(7, 1, 1, 1, 2))

  test("a token's position ends after its last character"):
    val ends = lexer.lex("abc <<= 12\n\"a\\n\" (", 0).map(t => (t.position.endLine, t.position.endColumn)).toList
    assertEquals(ends, List((1, 4), (1, 8), (1, 11), (2, 6), (2, 8), (2, 8)))

  test("the position of the end of file is empty"):
    assertEquals(lexer.lex("a\n", 0)(1).position, errors.Pos(0, 2, 1, 2, 1))

  test("errors cover the whole wrong part"):
    assertEquals(errorEnd("a $ b"), (1, 4))
    assertEquals(errorEnd("\"ab\\xc\""), (1, 6))
    assertEquals(errorEnd("\"a\tb\""), (1, 4))
    // A string that is not closed goes on to the end of its line.
    assertEquals(errorEnd("\"abc\nd"), (1, 5))
    assertEquals(errorEnd("\"abc\r\nd"), (1, 5))
    assertEquals(errorEnd("\"abc\\"), (1, 6))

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
    assertEquals(errorAt("a\n  $"), (2, 3))

  test("an unknown byte that is not printable ASCII is shown as a number"):
    assertEquals(errorMessage("$"), "unexpected character $")
    assertEquals(errorMessage("\u00c3\u00a9"), "unexpected byte 195")
    assertEquals(errorMessage("\u0000"), "unexpected byte 0")
