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

  // The part of the source that the position covers.
  def covered(source: String, pos: errors.Pos): String =
    source.substring(offset(source, pos.line, pos.column), offset(source, pos.endLine, pos.endColumn))

  def offset(source: String, line: Int, column: Int): Int =
    source.split("\n", -1).take(line - 1).map(_.length + 1).sum + column - 1

  // Checks what the position of the value of `return` covers.
  def assertCovers(expr: String, text: String)(using munit.Location): Unit =
    assertEquals(covered(inFunction("return " + expr), returned(expr).pos), text)

  // What the position of a binary operator covers, and where it is.
  def operator(expr: String): (String, (Int, Int)) =
    returned(expr).kind match
      case tree.ExprKind.Binary(_, opPos, _, _) =>
        (covered(inFunction("return " + expr), opPos), place(opPos))
      case _ => fail("not a Binary: " + expr)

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

  test("a function without -> has no return type"):
    assertEquals(printed("fn f() { return 1 }"), "fn f()\n  return 1\n")
    assertEquals(printed("fn f(a: int) { }"), "fn f(a: int)\n")

  // Variables and assignment

  test("let and var"):
    assertEquals(statements("let x = 1"), List("let x = 1"))
    assertEquals(statements("var x = 1 + 2"), List("var x = (1 + 2)"))
    assertEquals(statements("let x: int = 1\nvar y: bool = x"), List("let x: int = 1", "var y: bool = x"))

  test("let _ throws a value away"):
    assertEquals(statements("let _ = f()"), List("let _ = f()"))
    assertEquals(statements("let _: int = f()"), List("let _: int = f()"))
    assertEquals(errorInFunction("var _ = 1"), (2, 5))

  test("_ is not a value or a target"):
    assertEquals(errorInFunction("_"), (2, 1))
    assertEquals(errorInFunction("_ = 1"), (2, 1))
    assertEquals(errorInFunction("return _ + 1"), (2, 8))

  test("incomplete let and var"):
    assertEquals(errorInFunction("let = 1"), (2, 5))
    assertEquals(errorInFunction("let 1 = 2"), (2, 5))
    assertEquals(errorInFunction("let x"), (3, 1))
    assertEquals(errorInFunction("let x 1"), (2, 7))
    assertEquals(errorInFunction("let x += 1"), (2, 7))
    assertEquals(errorInFunction("let x: = 1"), (2, 8))
    assertEquals(errorInFunction("let x: int 1"), (2, 12))
    assertEquals(errorInFunction("var x ="), (3, 1))

  test("assignment"):
    assertEquals(statements("x = 1"), List("x = 1"))
    assertEquals(statements("x = y + 1; y = 2"), List("x = (y + 1)", "y = 2"))

  test("every compound assignment"):
    for op <- List("+", "-", "*", "/", "%", "<<", ">>", "&", "^", "|") do
      assertEquals(statements("x " + op + "= 1 + 2"), List("x " + op + "= (1 + 2)"))

  // The checker rejects the ones that are not variables.
  test("the target of an assignment may be any expression"):
    assertEquals(statements("f(1) = 2"), List("f(1) = 2"))
    assertEquals(statements("a + b *= 2"), List("(a + b) *= 2"))

  test("an assignment is not an expression"):
    assertEquals(errorInFunction("a = b = c"), (2, 7))
    assertEquals(errorInFunction("(a = b)"), (2, 4))
    assertEquals(errorInFunction("f(a = b)"), (2, 5))
    assertEquals(errorInFunction("(let a = 1)"), (2, 2))

  test("a newline may come after the operator of an assignment, not before it"):
    assertEquals(statements("x =\n1"), List("x = 1"))
    assertEquals(statements("x +=\n1"), List("x += 1"))
    assertEquals(statements("let x =\n1"), List("let x = 1"))
    assertEquals(errorInFunction("x\n= 1"), (3, 1))
    assertEquals(errorInFunction("x\n+= 1"), (3, 1))

  // Expressions as statements

  test("an expression is a statement"):
    assertEquals(statements("f(1)\nx + 1\n2"), List("f(1)", "(x + 1)", "2"))

  test("a statement may start with - only if no space follows"):
    assertEquals(statements("-1"), List("-1"))
    assertEquals(statements("-a - 1"), List("((-a) - 1)"))
    assertEquals(statements("-(1)"), List("(-1)"))
    assertEquals(errorInFunction("- 1"), (2, 1))
    assertEquals(errorInFunction("- a"), (2, 1))
    assertEquals(errorInFunction("-\na"), (2, 1))
    assertEquals(errorInFunction("-\n a"), (2, 1))
    assertEquals(errorInFunction("a; - 1"), (2, 4))
    assertEquals(errorInFunction("{ - 1 }"), (2, 3))

  test("- followed by a space is fine later in a statement"):
    assertEquals(statements("let x = - 1"), List("let x = -1"))
    assertEquals(statements("(- a)"), List("(-a)"))

  // Expressions

  test("the value ()"):
    assertEquals(grouped("()"), "()")
    assertEquals(grouped("(())"), "()")
    assertEquals(grouped("f((), (\n))"), "f((), ())")

  test("a block is an expression"):
    assertEquals(statements("{ }"), List("{ }"))
    assertEquals(statements("{ 1 }"), List("{ 1 }"))
    assertEquals(statements("let x = { let y = 1; y + 1 }"), List("let x = { let y = 1; (y + 1) }"))
    assertEquals(statements("{ { 1 } + 2 }"), List("{ ({ 1 } + 2) }"))
    assertEquals(grouped("f({ 1 }, 2)"), "f({ 1 }, 2)")

  test("statements in a block are separated as in a function"):
    assertEquals(statements("{\n;f()\ng();;h()\n}"), List("{ f(); g(); h() }"))
    assertEquals(errorInFunction("{ f() g() }"), (2, 7))

  test("a block in parentheses keeps its newlines"):
    assertEquals(statements("({ f(x)\n(y) })"), List("{ f(x); y }"))
    assertEquals(statements("f({ a\n-1 })"), List("f({ a; -1 })"))

  test("after a block in parentheses, newlines are ignored again"):
    assertEquals(statements("({ 1 }\n+ 2)"), List("({ 1 } + 2)"))
    assertEquals(statements("({ (1) }\n+ 2)"), List("({ 1 } + 2)"))
    assertEquals(errorInFunction("{ (1) }\n+ 2"), (3, 1))

  test("return is an expression, and takes everything after it"):
    assertEquals(statements("1 + return 2 + 3"), List("(1 + (return (2 + 3)))"))
    assertEquals(statements("(return 1) + 2"), List("((return 1) + 2)"))
    assertEquals(statements("(return f)(1)"), List("(return f)(1)"))
    assertEquals(statements("-return 1"), List("(-(return 1))"))
    assertEquals(statements("return return 1"), List("return return 1"))
    assertEquals(statements("return { 1 }"), List("return { 1 }"))

  test("return without a value"):
    assertEquals(printed("fn f() { return }"), "fn f()\n  return\n")
    assertEquals(statements("return; return"), List("return", "return"))
    assertEquals(statements("(return)"), List("return"))
    assertEquals(statements("f(return, 1)"), List("f(return, 1)"))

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
  test("true and false"):
    assertEquals(grouped("true"), "true")
    assertEquals(grouped("f(false)"), "f(false)")

  test("every comparison"):
    for op <- List("==", "!=", "<", "<=", ">", ">=") do
      assertEquals(grouped("a " + op + " b"), "(a " + op + " b)")

  test("comparisons bind looser than |, && looser still, and || loosest"):
    assertEquals(grouped("a | b == c | d"), "((a | b) == (c | d))")
    assertEquals(grouped("a & 1 == 0"), "((a & 1) == 0)")
    assertEquals(grouped("a < b && c >= d"), "((a < b) && (c >= d))")
    assertEquals(grouped("a && b || c && d"), "((a && b) || (c && d))")
    assertEquals(grouped("a || b && c || d"), "((a || (b && c)) || d)")
    assertEquals(grouped("a && b && c"), "((a && b) && c)")

  test("comparisons cannot be chained"):
    assertEquals(errorInFunction("return a < b < c"), (2, 14))
    assertEquals(errorInFunction("return a == b == c"), (2, 15))
    assertEquals(errorInFunction("return a + 1 < b * 2 != c"), (2, 22))
    assertEquals(errorInFunction("return x && a < b > c"), (2, 19))
    assertEquals(errorInFunction("return (a\n< b\n< c)"), (4, 1))

  test("comparisons in parentheses can be compared"):
    assertEquals(grouped("(a < b) == c"), "((a < b) == c)")
    assertEquals(grouped("a == (b < c)"), "(a == (b < c))")
    assertEquals(grouped("(a < b) != (c < d)"), "((a < b) != (c < d))")

  test("! binds like the other prefix operators"):
    assertEquals(grouped("!a"), "(!a)")
    assertEquals(grouped("!!a"), "(!(!a))")
    assertEquals(grouped("!a == b"), "((!a) == b)")
    assertEquals(grouped("!f(1) && b"), "((!f(1)) && b)")
    assertEquals(grouped("!(a && b)"), "(!(a && b))")
    assertEquals(grouped("!-1"), "(!-1)")
    assertEquals(grouped("-!a"), "(-(!a))")

  test("return after && takes everything after it"):
    assertEquals(statements("a && return b || c"), List("(a && (return (b || c)))"))

  test("if"):
    assertEquals(statements("if a { f() }"), List("if a { f() }"))
    assertEquals(statements("if a { 1 } else { 2 }"), List("if a { 1 } else { 2 }"))
    assertEquals(statements("if a < b && c { } else { }"), List("if ((a < b) && c) { } else { }"))
    assertEquals(statements("if a { 1 } else if b { 2 } else if c { 3 } else { 4 }"),
      List("if a { 1 } else if b { 2 } else if c { 3 } else { 4 }"))

  test("an if is an expression"):
    assertEquals(statements("let x = if a { 1 } else { 2 }"), List("let x = if a { 1 } else { 2 }"))
    assertEquals(grouped("if a { 1 } else { 2 } + 3"), "(if a { 1 } else { 2 } + 3)")
    assertEquals(grouped("1 + if a { 1 } else { 2 }"), "(1 + if a { 1 } else { 2 })")
    assertEquals(grouped("f(if a { 1 } else { 2 }, 3)"), "f(if a { 1 } else { 2 }, 3)")
    assertEquals(grouped("if a { 1 } else if b { 2 } else { 3 } + 4"),
      "(if a { 1 } else if b { 2 } else { 3 } + 4)")
    assertEquals(statements("if (return) { }"), List("if (return) { }"))
    assertEquals(statements("if if a { b } else { c } { d }"), List("if if a { b } else { c } { d }"))

  test("else may start the line after }, other parts of an if may not"):
    assertEquals(statements("if a { 1 }\nelse { 2 }"), List("if a { 1 } else { 2 }"))
    assertEquals(statements("if a {\n1\n}\n\nelse if b {\n2\n}"), List("if a { 1 } else if b { 2 }"))
    assertEquals(statements("if a { 1 } else\nif b { 2 }"), List("if a { 1 } else if b { 2 }"))
    assertEquals(errorInFunction("if a\n{ 1 }"), (3, 1))
    assertEquals(errorInFunction("if a { 1 } else\n{ 2 }"), (3, 1))
    assertEquals(errorInFunction("(if a\n{ 1 })"), (3, 1))
    assertEquals(errorInFunction("if a { 1 }; else { 2 }"), (2, 13))

  test("after an if, a new line is a new statement"):
    assertEquals(statements("if a { }\n(b)"), List("if a { }", "b"))
    assertEquals(statements("if a { } else { }\n-1"), List("if a { } else { }", "-1"))
    assertEquals(errorInFunction("if a { } b"), (2, 10))

  test("an if in parentheses keeps the newlines in its blocks"):
    assertEquals(grouped("(if c { f(x)\n(y) } else { z })"), "if c { f(x); y } else { z }")
    assertEquals(grouped("(if c { 1 }\nelse { 2 }\n+ 3)"), "(if c { 1 } else { 2 } + 3)")

  test("a condition ends at a newline, unless it is in parentheses"):
    assertEquals(errorInFunction("if a\n&& b { }"), (3, 1))
    assertEquals(statements("if a &&\nb { }"), List("if (a && b) { }"))
    assertEquals(statements("if (a\n&& b) { }"), List("if (a && b) { }"))

  test("while"):
    assertEquals(statements("while a < 3 { f(a) }"), List("while (a < 3) { f(a) }"))
    assertEquals(statements("while a {\nb = 1\nif c { break }\ncontinue\n}\nd"),
      List("while a { b = 1; if c { break }; continue }", "d"))
    assertEquals(statements("let x = while a { }"), List("let x = while a { }"))
    assertEquals(statements("(while a {\nb\n(c)\n})"), List("while a { b; c }"))

  test("the { of a while is on the same line"):
    assertEquals(errorInFunction("while a\n{ }"), (3, 1))
    assertEquals(errorInFunction("while a f()"), (2, 9))

  test("break and continue have no value"):
    assertEquals(statements("a && break || continue"), List("((a && break) || continue)"))
    assertEquals(errorInFunction("break 1"), (2, 7))
    assertEquals(errorInFunction("continue f()"), (2, 10))
    assertEquals(statements("break\n1"), List("break", "1"))

  test("strings"):
    assertEquals(grouped("panic(\"a\\n\\\"b\\\"\")"), "panic(\"a\\n\\\"b\\\"\")")
    assertEquals(grouped("\"\" == x"), "(\"\" == x)")
    assertEquals(grouped("\"\\n\\t\\r\\\\\\\"\""), "\"\\n\\t\\r\\\\\\\"\"")

  test("incomplete ifs"):
    assertEquals(errorInFunction("if a"), (3, 1))
    assertEquals(errorInFunction("if a f()"), (2, 6))
    assertEquals(errorInFunction("if a { } else f()"), (2, 15))
    assertEquals(errorInFunction("else { }"), (2, 1))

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
    assertEquals(statements("return a\n-1"), List("return a", "-1"))
    assertEquals(grouped("(a\n- 1)"), "(a - 1)")

  test("a newline before ( ends the expression"):
    assertEquals(statements("return f\n(1)"), List("return f", "1"))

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
    assertEquals(statements("return f()\n(1)"), List("return f()", "1"))

  test("an inner closing parenthesis does not end the outer ones"):
    assertEquals(grouped("((1)\n+ 2)"), "(1 + 2)")
    assertEquals(grouped("f(g(1)\n+ 2)"), "f((g(1) + 2))")

  test("the value of return starts on the same line, except inside parentheses"):
    assertEquals(statements("return\n1"), List("return", "1"))
    assertEquals(statements("(return\n1)"), List("return 1"))
    assertEquals(statements("(return\n)"), List("return"))
    assertEquals(statements("({ return\n1 })"), List("{ return; 1 }"))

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

  test("the position of a function, parameter or type covers its name"):
    val source = "fn add(first: int) -> bool { }"
    val function = parseSource(source).functions(0)
    assertEquals(covered(source, function.pos), "add")
    assertEquals(covered(source, function.parameters(0).pos), "first")
    assertEquals(covered(source, function.parameters(0).paramType.pos), "int")
    assertEquals(covered(source, function.body.pos), "{ }")

  test("the position of an expression covers all of it"):
    val expressions = List(
      "abc", "123", "-1", "true", "\"a\\n\"", "()", "( )",
      "-a", "- -a", "!a", "1 + 2", "1 + 2 + 3", "a + b * c", "a * b + c", "a <= b", "a && b", "a || b && c",
      "f(1)", "f()", "f(1)(2)", "f(1, 2) + g( )",
      "{ 1 }", "{ }", "if a { 1 }", "if a { 1 } else { 2 }", "if a { 1 } else if b { 2 }", "while a { }",
      "break", "continue", "return", "return 1 + 2"
    )
    for expression <- expressions do assertCovers(expression, expression)

  test("the position of an expression leaves out what surrounds it"):
    assertCovers("1 + 2 // three", "1 + 2")
    assertCovers("{ 1 } ;", "{ 1 }")

  test("parentheses belong to the expression inside them"):
    for expression <- List("(1)", "((a))", "(1 + 2) * 3", "1 * (2 + 3)", "(f)(1)", "-(1)", "(-1)") do
      assertCovers(expression, expression)

  test("the position of an expression may span lines"):
    for expression <- List("1 +\n 2", "f(\n1\n)", "{\n1\n}", "(a\n)") do assertCovers(expression, expression)

  test("the sides of an operator have positions of their own"):
    val source = inFunction("return (a + 1) * f(b)")
    returned("(a + 1) * f(b)").kind match
      case tree.ExprKind.Binary(_, _, left, right) =>
        assertEquals(covered(source, left.pos), "(a + 1)")
        assertEquals(covered(source, right.pos), "f(b)")
      case _ => fail("expected a Binary")

  test("a binary operator keeps the position of its symbol"):
    assertEquals(operator("1 + 2"), ("+", (2, 10)))
    assertEquals(operator("1 + 2 + 3"), ("+", (2, 14)))
    assertEquals(operator("a << b"), ("<<", (2, 10)))
    assertEquals(operator("a * b - c"), ("-", (2, 14)))
    assertEquals(operator("a <= b"), ("<=", (2, 10)))

  test("let and var are at the name, an assignment at its operator"):
    for (body, text, column) <- List(
      ("  let abc = 1", "abc", 7), ("var x: int = 1", "x", 5), ("let _ = 1", "_", 5),
      ("x = 1", "=", 3), ("x <<= 1", "<<=", 3)
    ) do
      val pos = firstStmt(body).pos
      assertEquals(covered(inFunction(body), pos), text)
      assertEquals(place(pos), (2, column))

  test("an expression statement is where its expression is"):
    assertEquals(covered(inFunction("a + b"), firstStmt("a + b").pos), "a + b")
    assertEquals(covered(inFunction("return 1"), firstStmt("return 1").pos), "return 1")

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
    assertEquals(errorAt("fn f() int { }"), (1, 8))
    assertEquals(errorAt("fn f() -> { }"), (1, 11))
    assertEquals(errorAt("fn f() -> int return 1"), (1, 15))

  test("only statements are allowed in a body"):
    assertEquals(errorInFunction("int: x"), (2, 4))
    assertEquals(errorInFunction("fn g() -> int { }"), (2, 1))

  test("incomplete expressions"):
    assertEquals(errorInFunction("return + 1"), (2, 8))
    assertEquals(errorInFunction("return 1 + + 2"), (2, 12))
    assertEquals(errorInFunction("return * 1"), (2, 8))
    assertEquals(errorInFunction("return 1 -"), (3, 1))
    assertEquals(errorInFunction("return -"), (3, 1))
    assertEquals(errorInFunction("return (1 2)"), (2, 11))
    assertEquals(errorInFunction("return f(1 2)"), (2, 12))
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
    assertEquals(errorMessage("fn f() -> int {\n  return 1\n"), "expected a statement or }")
    assertEquals(errorMessage("fn f() { return"), "expected ;, }, or newline")
    assertEquals(errorMessage("fn f() int { }"), "expected -> or {")
    assertEquals(errorMessage(inFunction("let x 1")), "expected : or =")
    assertEquals(errorMessage(inFunction("let x: int 1")), "expected =")
    assertEquals(errorMessage(inFunction("let 1 = 2")), "expected variable name")
    assertEquals(errorMessage(inFunction("return a < b < c")), "comparisons cannot be chained")
    assertEquals(errorMessage(inFunction("if a f()")), "expected {")
    assertEquals(errorMessage(inFunction("if a { } else f()")), "expected { or if")
    assertEquals(errorMessage(inFunction("if a\n{ }")), "{ must be on the same line as if")
    assertEquals(errorMessage(inFunction("while a\n{ }")), "{ must be on the same line as while")
    assertEquals(errorMessage(inFunction("if a { } else\n{ }")), "{ must be on the same line as else")
    assertEquals(errorMessage(inFunction("- 1")), "a statement cannot start with - and a space")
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
