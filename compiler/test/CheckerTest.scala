class CheckerTest extends munit.FunSuite:
  def checkSource(source: String): typed.TypedProgram = checker.check(parser.parse(lexer.lex(source, 0)), 0)

  // main is function 0 and its value starts at line 2, column 8.
  // The other functions start on line 4.
  def withMain(expr: String, others: String): String =
    "fn main() -> int {\nreturn " + expr + "\n}\n" + others

  // A program whose only interesting function starts on line 1.
  def beforeMain(function: String): String =
    function + "\nfn main() -> int { return 0 }"

  // The value of the return that ends the function.
  def returned(function: typed.TypedFunction): typed.TypedExpr =
    lastValue(function).kind match
      case typed.TypedExprKind.Return(value) => value
      case _ => fail("the function does not end in a return")

  def lastValue(function: typed.TypedFunction): typed.TypedExpr =
    function.body.kind match
      case typed.TypedExprKind.Block(_, value) => value
      case _ => fail("the body is not a Block")

  def mainValue(expr: String, others: String = ""): typed.TypedExpr =
    returned(checkSource(withMain(expr, others)).functions(0))

  // Locals print as $index and functions as #index. A block always shows its value.
  def shown(expr: typed.TypedExpr): String = expr.kind match
    case typed.TypedExprKind.IntLiteral(value) => value.toString
    case typed.TypedExprKind.Unit => "()"
    case typed.TypedExprKind.Local(index) => "$" + index
    case typed.TypedExprKind.Binary(op, left, right) =>
      "(" + shown(left) + " " + ops.symbol(op) + " " + shown(right) + ")"
    case typed.TypedExprKind.Call(function, arguments) =>
      "#" + function + arguments.map(shown).mkString("(", ", ", ")")
    case typed.TypedExprKind.PrintInt(value) => "print_int(" + shown(value) + ")"
    case typed.TypedExprKind.Block(statements, value) =>
      (statements.map(shownStmt) :+ shown(value)).mkString("{ ", "; ", " }")
    case typed.TypedExprKind.Return(value) => "return " + shown(value)

  def shownStmt(stmt: typed.TypedStmt): String = stmt.kind match
    case typed.TypedStmtKind.Assign(local, op, value) =>
      "$" + local + " " + op.map(ops.symbol).getOrElse("") + "= " + shown(value)
    case typed.TypedStmtKind.Expression(value) => shown(value)

  def shownBody(function: typed.TypedFunction): String = shown(function.body)

  def place(pos: errors.Pos): (Int, Int) = (pos.line, pos.column)

  // Checks where the error is and that its message contains the text.
  def assertError(source: String, line: Int, column: Int, text: String = "")(using munit.Location): Unit =
    val e = intercept[errors.CompileError](checkSource(source))
    assertEquals(place(e.pos), (line, column), e.getMessage)
    assert(e.getMessage.contains(text), "\"" + e.getMessage + "\" does not contain " + text)

  val one = "fn one() -> int { return 1 }"
  val add = "fn add(a: int, b: int) -> int { return a + b }"

  // The typed tree

  test("functions keep their order, names and types"):
    val functions = checkSource(add + "\n" + one + "\nfn main() -> int { return 0 }").functions
    assertEquals(functions.map(_.name).toList, List("add", "one", "main"))
    assertEquals(functions.map(_.locals.map(_.typeId).toList).toList,
      List(List(typed.intType, typed.intType), Nil, Nil))
    assertEquals(functions.map(_.returnType).toList, List(typed.intType, typed.intType, typed.intType))

  test("parameters become locals, numbered from 0"):
    val source = beforeMain("fn f(a: int, b: int, c: int) -> int { return c + a + b }")
    assertEquals(shownBody(checkSource(source).functions(0)), "{ return (($2 + $0) + $1) }")

  test("each function numbers its own parameters"):
    val source = beforeMain("fn f(a: int, b: int) -> int { return b }\nfn g(b: int) -> int { return b }")
    val functions = checkSource(source).functions
    assertEquals(shownBody(functions(0)), "{ return $1 }")
    assertEquals(shownBody(functions(1)), "{ return $0 }")

  test("calls use the function's index, also before its declaration"):
    assertEquals(shown(mainValue("add(one(), 2) + one()", one + "\n" + add)), "(#2(#1(), 2) + #1())")

  test("a function may call itself"):
    val source = beforeMain("fn f(a: int) -> int { return f(a) }")
    assertEquals(shownBody(checkSource(source).functions(0)), "{ return #0($0) }")

  test("every expression has a type"):
    val sum = mainValue("one() + 2", one)
    assertEquals(sum.typeId, typed.intType)
    sum.kind match
      case typed.TypedExprKind.Binary(_, left, right) =>
        assertEquals(left.typeId, typed.intType)
        assertEquals(right.typeId, typed.intType)
      case _ => fail("expected a Binary")

  test("positions are the syntax tree's"):
    val main = checkSource(withMain("one() + 2", one)).functions(0)
    assertEquals(place(main.body.pos), (1, 18))
    assertEquals(place(lastValue(main).pos), (2, 1))
    val sum = returned(main)
    assertEquals(place(sum.pos), (2, 14))
    sum.kind match
      case typed.TypedExprKind.Binary(_, left, right) =>
        assertEquals(place(left.pos), (2, 8))
        assertEquals(place(right.pos), (2, 16))
      case _ => fail("expected a Binary")
    val local = checkSource(beforeMain("fn f(a: int) -> int { return a }")).functions(0)
    assertEquals(place(returned(local).pos), (1, 30))

  // Operators

  test("every binary operator"):
    for op <- List("+", "-", "*", "/", "%", "<<", ">>", "&", "^", "|") do
      val value = mainValue("1 " + op + " 2")
      assertEquals(shown(value), "(1 " + op + " 2)")
      assertEquals(value.typeId, typed.intType)
      assertEquals(place(value.pos), (2, 10))

  test("- before an expression subtracts it from 0"):
    assertEquals(shown(mainValue("-one()", one)), "(0 - #1())")
    assertEquals(shown(mainValue("-(1)")), "(0 - 1)")
    assertEquals(shown(mainValue("--1")), "(0 - -1)")

  test("a subtraction from 0 is at the -, with its type"):
    val value = mainValue("-one()", one)
    assertEquals(value.typeId, typed.intType)
    assertEquals(place(value.pos), (2, 8))
    value.kind match
      case typed.TypedExprKind.Binary(_, left, right) =>
        assertEquals(left.typeId, typed.intType)
        assertEquals(place(left.pos), (2, 8))
        assertEquals(place(right.pos), (2, 9))
      case _ => fail("expected a Binary")

  test("the operands of every operator are checked"):
    for op <- List("+", "-", "*", "/", "%", "<<", ">>", "&", "^", "|") do
      assertError(withMain("missing " + op + " 1", ""), 2, 8, "missing")
      assertError(withMain("1 " + op + " missing", ""), 2, 11 + op.length, "missing")
    assertError(withMain("-missing", ""), 2, 9, "missing")
    assertError(withMain("-one", one), 2, 9, "one")

  // Literals

  test("literals up to the largest int"):
    assertEquals(shown(mainValue("0")), "0")
    assertEquals(shown(mainValue("120")), "120")
    assertEquals(shown(mainValue("9223372036854775807")), "9223372036854775807")

  test("leading zeros do not count"):
    assertEquals(shown(mainValue("007")), "7")
    assertEquals(shown(mainValue("00009223372036854775807")), "9223372036854775807")

  test("larger literals are errors"):
    assertError(withMain("9223372036854775808", ""), 2, 8)
    assertError(withMain("9223372036854775810", ""), 2, 8)
    assertError(withMain("1 + 99999999999999999999999999", ""), 2, 12)
    // 2 to the power of 64 wraps round to 0.
    assertError(withMain("18446744073709551616", ""), 2, 8)

  test("negative literals down to the smallest int"):
    assertEquals(shown(mainValue("-1")), "-1")
    assertEquals(shown(mainValue("-0")), "0")
    assertEquals(shown(mainValue("-007")), "-7")
    assertEquals(shown(mainValue("-9223372036854775807")), "-9223372036854775807")
    assertEquals(shown(mainValue("-9223372036854775808")), "-9223372036854775808")

  test("smaller literals are errors"):
    assertError(withMain("-9223372036854775809", ""), 2, 8)
    assertError(withMain("-9223372036854775810", ""), 2, 8)
    assertError(withMain("-18446744073709551616", ""), 2, 8)
    assertError(withMain("-99999999999999999999999999", ""), 2, 8)

  test("the smallest int is only a literal directly after its -"):
    assertError(withMain("-(9223372036854775808)", ""), 2, 10)
    assertError(withMain("0 - 9223372036854775808", ""), 2, 12)

  // Declarations

  test("two functions with the same name"):
    assertError(withMain("0", one + "\n" + one), 5, 4, "one")
    assertError(withMain("0", "fn main() -> int { return 0 }"), 4, 4, "main")

  test("two parameters with the same name"):
    assertError(beforeMain("fn f(size: int, b: int, size: int) -> int { return b }"), 1, 25, "size")

  test("unknown types"):
    assertError(beforeMain("fn f(a: number) -> int { return a }"), 1, 9, "number")
    assertError(beforeMain("fn f() -> number { return 1 }"), 1, 11, "number")

  test("a program needs a main"):
    val e = intercept[errors.CompileError](checker.check(parser.parse(lexer.lex("\n" + one, 3)), 3))
    assertEquals(e.pos, errors.Pos(3, 1, 1))
    assert(e.getMessage.contains("main"))
    assertError("", 1, 1, "main")

  test("main takes no parameters"):
    assertError("\nfn main(a: int) -> int { return a }", 2, 4, "main")

  test("all declarations are checked before any body"):
    assertError(withMain("missing", "fn f() -> number { return 1 }"), 4, 11, "number")
    assertError("\nfn f() -> int { return missing }", 1, 1, "main")

  // Names

  test("unknown names"):
    assertError(withMain("missing", ""), 2, 8, "missing")
    assertError(withMain("1 + missing", ""), 2, 12, "missing")
    assertError(withMain("missing + 1", ""), 2, 8, "missing")
    assertError(withMain("missing(1)", ""), 2, 8, "missing")
    assertError(withMain("add(1, missing)", add), 2, 15, "missing")

  test("another function's parameters are unknown"):
    assertError(withMain("size", "fn f(size: int) -> int { return size }"), 2, 8, "size")
    // Here f is checked before main.
    assertError("fn f(size: int) -> int { return size }\nfn main() -> int { return size }", 2, 27, "size")

  test("a parameter hides a function with the same name"):
    val source = withMain("0", one + "\nfn f(one: int) -> int { return one }")
    assertEquals(shownBody(checkSource(source).functions(2)), "{ return $0 }")
    assertError(withMain("0", one + "\nfn f(one: int) -> int { return one() }"), 5, 32, "one")

  test("a parameter may have its own function's name"):
    val source = beforeMain("fn f(f: int) -> int { return f }")
    assertEquals(shownBody(checkSource(source).functions(0)), "{ return $0 }")

  test("a function is not a value"):
    assertError(withMain("one", one), 2, 8, "one")
    assertError(withMain("one + 1", one), 2, 8, "one")
    assertError(withMain("1 + one", one), 2, 12, "one")
    assertError(withMain("add(1, one)", one + "\n" + add), 2, 15, "one")

  // Calls

  test("only functions can be called"):
    assertError(withMain("1(2)", ""), 2, 8)
    assertError(withMain("one()()", one), 2, 8)
    assertError(withMain("(1 + 2)(3)", ""), 2, 11)

  test("a call needs the right number of arguments"):
    assertError(withMain("add()", add), 2, 8, "add")
    assertError(withMain("add(1)", add), 2, 8, "add")
    assertError(withMain("add(1, 2, 3)", add), 2, 8, "add")
    assertError(withMain("1 + one(1)", one), 2, 12, "one")

  test("the first error in an expression is reported"):
    assertError(withMain("first + second", ""), 2, 8, "first")
    assertError(withMain("add(first, second)", add), 2, 12, "first")
    assertError(withMain("add(missing)", add), 2, 8, "add")

  // Bodies

  test("a body without a return is an error at the function's name"):
    assertError(beforeMain("fn empty() -> int { }"), 1, 4)
    assertError(beforeMain("fn empty() -> int { ; }"), 1, 4)

  test("statements after a return are kept and checked"):
    val source = beforeMain("fn f() -> int { return 1; return 2 }")
    assertEquals(shownBody(checkSource(source).functions(0)), "{ return 1; return 2 }")
    assertError(beforeMain("fn f() -> int { return 1; return missing }"), 1, 34, "missing")
