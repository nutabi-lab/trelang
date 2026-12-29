class ParserTest extends munit.FunSuite:
  def parseSource(source: String): tree.Program = parser.parse(lexer.lex(source, 0))

  def printed(source: String): String =
    val out = StringBuilder()
    treeprinter.printProgram(out, parseSource(source))
    out.toString

  def printedStmt(stmt: tree.Stmt): String =
    val out = StringBuilder()
    treeprinter.printStmt(out, stmt)
    out.toString

  // The statements of a function, which start on line 2.
  def inFunction(body: String): String = "fn f() -> int {\n" + body + "\n}"

  def statements(body: String): List[String] =
    parseSource(inFunction(body)).functions(0).body.statements.map(printedStmt).toList

  // The first statement, which starts at line 2, column 1.
  def firstStmt(body: String): tree.Stmt =
    parseSource(inFunction(body)).functions(0).body.statements(0)

  def firstExpr(body: String): tree.Expr =
    firstStmt(body).kind match
      case tree.StmtKind.Expression(value) => value
      case _ => fail("not an expression: " + body)

  // The value of `return`, which starts at line 2, column 8.
  def returned(expr: String): tree.Expr =
    firstExpr("return " + expr).kind match
      case tree.ExprKind.Return(Some(value)) => value
      case _ => fail("not a return with a value: " + expr)

  def grouped(expr: String): String =
    val out = StringBuilder()
    treeprinter.printExpr(out, returned(expr))
    out.toString

  def place(pos: errors.Pos): (Int, Int) = (pos.line, pos.column)

  def errorAt(source: String): (Int, Int) =
    place(intercept[errors.CompileError](parseSource(source)).pos)

  def errorMessage(source: String): String =
    intercept[errors.CompileError](parseSource(source)).getMessage

  def errorInFunction(body: String): (Int, Int) = errorAt(inFunction(body))

  // Functions

  test("an empty file has no functions"):
    assertEquals(printed(""), "")
    assertEquals(printed("\n// nothing\n"), "")

  test("a function"):
    assertEquals(printed("fn main() -> int { return 42 }"),
      "fn main() -> int\n  return 42\n")

  test("parameters keep their order, names and types"):
    assertEquals(printed("fn f(a: int, b: str) -> bool { return a }"),
      "fn f(a: int, b: str) -> bool\n  return a\n")

  test("functions keep their order"):
    assertEquals(printed("fn a() -> int { return 1 }\n\nfn b() -> int { return 2 }"),
      "fn a() -> int\n  return 1\nfn b() -> int\n  return 2\n")

  test("a body may be empty"):
    assertEquals(printed("fn f() -> int { }"), "fn f() -> int\n")

  test("parameters may be on lines of their own"):
    assertEquals(printed("fn f(\n  a: int,\n  b: int\n) -> int {\n  return a\n}"),
      "fn f(a: int, b: int) -> int\n  return a\n")

  // Expressions

  test("names and literals"):
    assertEquals(grouped("x"), "x")
    assertEquals(grouped("7"), "7")

  test("a literal keeps its text, however long"):
    assertEquals(grouped("0099999999999999999999"), "0099999999999999999999")

  test("+ groups to the left"):
    assertEquals(grouped("1 + 2"), "(1 + 2)")
    assertEquals(grouped("1 + 2 + 3 + 4"), "(((1 + 2) + 3) + 4)")

  test("parentheses change the grouping"):
    assertEquals(grouped("1 + (2 + 3)"), "(1 + (2 + 3))")
    assertEquals(grouped("((1))"), "1")

  test("calls"):
    assertEquals(grouped("f()"), "f()")
    assertEquals(grouped("f(1)"), "f(1)")
    assertEquals(grouped("f(1, x, 3)"), "f(1, x, 3)")

  test("an argument may be any expression"):
    assertEquals(grouped("f(g(1, 2), 3 + 4 + 5)"), "f(g(1, 2), ((3 + 4) + 5))")

  test("a call binds tighter than +"):
    assertEquals(grouped("a + f(1) + b"), "((a + f(1)) + b)")

  test("every binary operator"):
    for op <- List("+", "-", "*", "/", "%", "<<", ">>", "&", "^", "|") do
      assertEquals(grouped("a " + op + " b"), "(a " + op + " b)")

  test("operators on the same level group to the left"):
    assertEquals(grouped("a - b + c - d"), "(((a - b) + c) - d)")
    assertEquals(grouped("a / b * c % d"), "(((a / b) * c) % d)")
    assertEquals(grouped("a << b >> c << d"), "(((a << b) >> c) << d)")
    assertEquals(grouped("a & b & c"), "((a & b) & c)")
    assertEquals(grouped("a ^ b ^ c"), "((a ^ b) ^ c)")
    assertEquals(grouped("a | b | c"), "((a | b) | c)")

  // Each pair is tried in both orders.
  test("each level binds tighter than the next"):
    assertEquals(grouped("a * b + c"), "((a * b) + c)")
    assertEquals(grouped("a + b * c"), "(a + (b * c))")
    assertEquals(grouped("a - b << c"), "((a - b) << c)")
    assertEquals(grouped("a << b - c"), "(a << (b - c))")
    assertEquals(grouped("a >> b & c"), "((a >> b) & c)")
    assertEquals(grouped("a & b >> c"), "(a & (b >> c))")
    assertEquals(grouped("a & b ^ c"), "((a & b) ^ c)")
    assertEquals(grouped("a ^ b & c"), "(a ^ (b & c))")
    assertEquals(grouped("a ^ b | c"), "((a ^ b) | c)")
    assertEquals(grouped("a | b ^ c"), "(a | (b ^ c))")

  test("all levels together"):
    assertEquals(grouped("a | b ^ c & d << e + f * g"), "(a | (b ^ (c & (d << (e + (f * g))))))")
    assertEquals(grouped("a * b + c << d & e ^ f | g"), "((((((a * b) + c) << d) & e) ^ f) | g)")

  // A Negate prints in parentheses, a negative literal without them.
  test("- before a number is part of the literal"):
    assertEquals(grouped("-1"), "-1")
    assertEquals(grouped("-9223372036854775808"), "-9223372036854775808")
    assertEquals(grouped("a + -1"), "(a + -1)")
    assertEquals(grouped("f(-1, -2)"), "f(-1, -2)")

  test("- before anything else is a Negate"):
    assertEquals(grouped("-a"), "(-a)")
    assertEquals(grouped("-(1)"), "(-1)")
    assertEquals(grouped("--a"), "(-(-a))")
    assertEquals(grouped("--1"), "(--1)")

  test("- after an operand subtracts"):
    assertEquals(grouped("a-1"), "(a - 1)")
    assertEquals(grouped("a -1"), "(a - 1)")
    assertEquals(grouped("1 - -1"), "(1 - -1)")
    assertEquals(grouped("a - -b"), "(a - (-b))")
    assertEquals(grouped("f(1) - 1"), "(f(1) - 1)")

  test("a prefix - binds tighter than binary operators, but not than calls"):
    assertEquals(grouped("-a * b"), "((-a) * b)")
    assertEquals(grouped("a * -b"), "(a * (-b))")
    assertEquals(grouped("-a - b"), "((-a) - b)")
    assertEquals(grouped("-f(1)"), "(-f(1))")
    assertEquals(grouped("-(a + b)"), "(-(a + b))")

  test("the result of a call or parentheses can be called"):
    assertEquals(grouped("f(1)(2)"), "f(1)(2)")
    assertEquals(grouped("(f)(1)"), "f(1)")

  // Newlines and semicolons

  test("a newline or a semicolon separates statements"):
    val expected = List("return 1", "return 2")
    assertEquals(statements("return 1\nreturn 2"), expected)
    assertEquals(statements("return 1; return 2"), expected)
    assertEquals(statements("return 1;\nreturn 2;"), expected)

  test("extra semicolons are like blank lines"):
    assertEquals(statements("; return 1;; return 2;;"), List("return 1", "return 2"))
    assertEquals(statements(";"), Nil)

  test("two statements on a line need a semicolon"):
    assertEquals(errorInFunction("return 1 return 2"), (2, 10))
    assertEquals(errorInFunction("return f(1) return 2"), (2, 13))

  test("a newline after + is ignored"):
    assertEquals(grouped("1 +\n 2 +\n\n 3"), "((1 + 2) + 3)")

  test("a newline before + ends the expression"):
    assertEquals(errorInFunction("return 1\n+ 2"), (3, 1))

  test("a newline before - ends the expression, except inside parentheses"):
    assertEquals(errorInFunction("return a\n- 1"), (3, 1))
    assertEquals(errorInFunction("return a\n-1"), (3, 1))
    assertEquals(grouped("(a\n- 1)"), "(a - 1)")

  test("a newline before ( ends the expression"):
    assertEquals(errorInFunction("return f\n(1)"), (3, 1))

  test("newlines inside parentheses are ignored"):
    assertEquals(grouped("(1\n+ 2)"), "(1 + 2)")
    assertEquals(grouped("(\n1 + 2\n)"), "(1 + 2)")
    assertEquals(grouped("(f\n(1))"), "f(1)")

  test("newlines inside a call are ignored"):
    assertEquals(grouped("f(\n1\n+ 2\n,\n3\n)"), "f((1 + 2), 3)")
    assertEquals(grouped("f(\n)"), "f()")

  test("newlines count again after the closing parenthesis"):
    assertEquals(errorInFunction("return (1)\n+ 2"), (3, 1))
    assertEquals(errorInFunction("return f(1)\n+ 2"), (3, 1))
    assertEquals(errorInFunction("return f()\n(1)"), (3, 1))

  test("an inner closing parenthesis does not end the outer ones"):
    assertEquals(grouped("((1)\n+ 2)"), "(1 + 2)")
    assertEquals(grouped("f(g(1)\n+ 2)"), "f((g(1) + 2))")

  test("the value of return starts on the same line"):
    assertEquals(errorInFunction("return\n1"), (3, 1))

  test("the { of a function is on the same line"):
    assertEquals(errorAt("fn f() -> int\n{ return 1 }"), (2, 1))

  // Positions

  test("positions of a function and its parts"):
    val function = parseSource("fn add(a: int, b: str) -> bool {\n  return a\n}").functions(0)
    assertEquals(place(function.pos), (1, 4))
    assertEquals(place(function.parameters(0).pos), (1, 8))
    assertEquals(place(function.parameters(0).paramType.pos), (1, 11))
    assertEquals(place(function.parameters(1).pos), (1, 16))
    assertEquals(place(function.parameters(1).paramType.pos), (1, 19))
    assertEquals(function.returnType.map(t => place(t.pos)), Some((1, 27)))
    assertEquals(place(function.body.pos), (1, 32))
    assertEquals(place(function.body.statements(0).pos), (2, 3))

  test("names and literals are at their first character"):
    assertEquals(place(returned("abc").pos), (2, 8))
    assertEquals(place(returned("123").pos), (2, 8))
    assertEquals(place(returned("(1)").pos), (2, 9))

  test("an addition is at its +"):
    assertEquals(place(returned("1 + 2").pos), (2, 10))
    assertEquals(place(returned("1 + 2 + 3").pos), (2, 14))

  test("other operators are at their first character"):
    assertEquals(place(returned("a << b").pos), (2, 10))
    assertEquals(place(returned("a + b * c").pos), (2, 10))
    assertEquals(place(returned("a * b + c").pos), (2, 14))
    assertEquals(place(returned("-a").pos), (2, 8))
    assertEquals(place(returned("-1").pos), (2, 8))

  test("a call is at its callee"):
    assertEquals(place(returned("f(1)").pos), (2, 8))
    assertEquals(place(returned("(f)(1)").pos), (2, 9))

  // Errors are at the first token that does not fit.

  test("only functions are allowed at the top level"):
    assertEquals(errorAt("return 1"), (1, 1))
    assertEquals(errorAt("fn f() -> int { return 1 } }"), (1, 28))

  test("incomplete function headers"):
    assertEquals(errorAt("fn () -> int { }"), (1, 4))
    assertEquals(errorAt("fn f -> int { }"), (1, 6))
    assertEquals(errorAt("fn f(a) -> int { }"), (1, 7))
    assertEquals(errorAt("fn f(a:) -> int { }"), (1, 8))
    assertEquals(errorAt("fn f(a: int b: int) -> int { }"), (1, 13))
    assertEquals(errorAt("fn f() { }"), (1, 8))
    assertEquals(errorAt("fn f() -> { }"), (1, 11))
    assertEquals(errorAt("fn f() -> int return 1"), (1, 15))

  test("only statements are allowed in a body"):
    assertEquals(errorInFunction("1"), (2, 1))
    assertEquals(errorInFunction("fn g() -> int { }"), (2, 1))

  test("incomplete expressions"):
    assertEquals(errorInFunction("return + 1"), (2, 8))
    assertEquals(errorInFunction("return 1 + + 2"), (2, 12))
    assertEquals(errorInFunction("return * 1"), (2, 8))
    assertEquals(errorInFunction("return 1 -"), (3, 1))
    assertEquals(errorInFunction("return -"), (3, 1))
    assertEquals(errorInFunction("return ()"), (2, 9))
    assertEquals(errorInFunction("return (1 2)"), (2, 11))
    assertEquals(errorInFunction("return f(1 2)"), (2, 12))
    assertEquals(errorAt("fn f() -> int { return }"), (1, 24))
    assertEquals(errorAt("fn f() -> int { return 1 + }"), (1, 28))

  test("a comma needs something on both sides"):
    assertEquals(errorInFunction("return f(1,)"), (2, 12))
    assertEquals(errorInFunction("return f(,1)"), (2, 10))
    assertEquals(errorAt("fn f(a: int,) -> int { }"), (1, 13))

  test("a newline does not replace a comma"):
    assertEquals(errorInFunction("return f(1\n2)"), (3, 1))
    assertEquals(errorAt("fn f(a: int\nb: int) -> int { }"), (2, 1))

  test("a missing } is an error"):
    assertEquals(errorAt("fn f() -> int {"), (1, 16))
    assertEquals(errorAt("fn f() -> int {\n  return 1\n"), (3, 1))
    assertEquals(errorAt("fn f() -> int {\nreturn 1\nfn g() -> int { }"), (3, 1))

  test("messages name everything that fits"):
    assertEquals(errorMessage("fn f() -> int {\n  return 1\n"), "expected return or }")
    assertEquals(errorMessage(inFunction("return f(1 2)")), "expected , or )")
    assertEquals(errorMessage(inFunction("return (1 2)")), "expected )")
    assertEquals(errorMessage("fn f(a: int b: int) -> int { }"), "expected , or )")

  test("the message about { on the next line needs a {"):
    assertEquals(errorMessage("fn f() -> int\n{ }"),
      "{ must be on the same line as function declaration")
    assertEquals(errorMessage("fn f() -> int\nfn g() -> int { }"), "expected {")

  test("a file that ends too early"):
    assertEquals(errorAt("fn"), (1, 3))
    assertEquals(errorAt("fn f() -> int { return 1"), (1, 25))
    assertEquals(errorAt("fn f() -> int { return f(1"), (1, 27))
    assertEquals(errorAt("fn f() -> int { return (1"), (1, 26))
