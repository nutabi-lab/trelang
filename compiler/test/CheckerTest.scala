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
    case typed.TypedExprKind.BoolLiteral(value) => value.toString
    case typed.TypedExprKind.Unit => "()"
    case typed.TypedExprKind.Local(index) => "$" + index
    case typed.TypedExprKind.Binary(op, _, left, right) =>
      "(" + shown(left) + " " + ops.symbol(op) + " " + shown(right) + ")"
    case typed.TypedExprKind.Not(operand) => "(!" + shown(operand) + ")"
    case typed.TypedExprKind.And(left, right) => "(" + shown(left) + " && " + shown(right) + ")"
    case typed.TypedExprKind.Or(left, right) => "(" + shown(left) + " || " + shown(right) + ")"
    case typed.TypedExprKind.If(condition, body, otherwise) =>
      "if " + shown(condition) + " " + shown(body) + " else " + shown(otherwise)
    case typed.TypedExprKind.Call(function, arguments) =>
      "#" + function + arguments.map(shown).mkString("(", ", ", ")")
    case typed.TypedExprKind.PrintInt(value) => "print_int(" + shown(value) + ")"
    case typed.TypedExprKind.Block(statements, value) =>
      (statements.map(shownStmt) :+ shown(value)).mkString("{ ", "; ", " }")
    case typed.TypedExprKind.Panic(message) => "panic(" + message + ")"
    case typed.TypedExprKind.Exit(code) => "exit(" + shown(code) + ")"
    case typed.TypedExprKind.While(condition, body) => "while " + shown(condition) + " " + shown(body)
    case typed.TypedExprKind.Return(value) => "return " + shown(value)
    case typed.TypedExprKind.Break => "break"
    case typed.TypedExprKind.Continue => "continue"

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
      case typed.TypedExprKind.Binary(_, _, left, right) =>
        assertEquals(left.typeId, typed.intType)
        assertEquals(right.typeId, typed.intType)
      case _ => fail("expected a Binary")

  test("positions are the syntax tree's"):
    val main = checkSource(withMain("one() + 2", one)).functions(0)
    assertEquals(place(main.body.pos), (1, 18))
    assertEquals(place(lastValue(main).pos), (2, 1))
    val sum = returned(main)
    assertEquals(place(sum.pos), (2, 8))
    sum.kind match
      case typed.TypedExprKind.Binary(_, opPos, left, right) =>
        assertEquals(place(opPos), (2, 14))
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
      assertEquals(place(value.pos), (2, 8))

  test("- before an expression subtracts it from 0"):
    assertEquals(shown(mainValue("-one()", one)), "(0 - #1())")
    assertEquals(shown(mainValue("-(1)")), "(0 - 1)")
    assertEquals(shown(mainValue("--1")), "(0 - -1)")

  test("a subtraction from 0 is at the -, with its type"):
    val value = mainValue("-one()", one)
    assertEquals(value.typeId, typed.intType)
    assertEquals(place(value.pos), (2, 8))
    value.kind match
      case typed.TypedExprKind.Binary(_, opPos, left, right) =>
        assertEquals(opPos, errors.Pos(0, 2, 8, 2, 9))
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
    assertError(withMain("-(9223372036854775808)", ""), 2, 9)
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
    assertEquals(e.pos, errors.Pos(3, 1, 1, 1, 1))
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
    assertError(withMain("(1 + 2)(3)", ""), 2, 8)

  test("a call needs the right number of arguments"):
    assertError(withMain("add()", add), 2, 8, "add")
    assertError(withMain("add(1)", add), 2, 8, "add")
    assertError(withMain("add(1, 2, 3)", add), 2, 8, "add")
    assertError(withMain("1 + one(1)", one), 2, 12, "one")

  test("the first error in an expression is reported"):
    assertError(withMain("first + second", ""), 2, 8, "first")
    assertError(withMain("add(first, second)", add), 2, 12, "first")
    assertError(withMain("add(missing)", add), 2, 8, "add")

  // Variables

  // f is function 0 and takes an int. Its body starts on line 2.
  def inFunction(body: String): String =
    "fn f(a: int) {\n" + body + "\n}\nfn one() -> int { return 1 }\nfn main() -> int { return 0 }"

  def checkedBody(body: String, others: String = ""): String =
    shownBody(checkSource(inFunction(body) + others).functions(0))

  def assertBodyError(body: String, line: Int, column: Int, text: String = "")(using munit.Location): Unit =
    assertError(inFunction(body), line, column, text)

  test("variables become locals after the parameters"):
    val f = checkSource(inFunction("let x = 1\nvar y = a\nlet z: int = x + y")).functions(0)
    assertEquals(shownBody(f), "{ $1 = 1; $2 = $0; $3 = ($1 + $2); () }")
    assertEquals(f.paramCount, 1)
    assertEquals(f.locals.toList, List(
      typed.LocalVar(typed.intType, false), typed.LocalVar(typed.intType, false),
      typed.LocalVar(typed.intType, true), typed.LocalVar(typed.intType, false)))

  test("each function has its own variables"):
    val functions = checkSource("fn f() { let x = 1 }\nfn main() -> int { let y = 2; y }").functions
    assertEquals(functions.map(_.locals.length).toList, List(1, 1))
    assertEquals(shownBody(functions(1)), "{ $0 = 2; $0 }")

  test("a variable may be a unit"):
    val f = checkSource(inFunction("let x = ()\nlet y: unit = x")).functions(0)
    assertEquals(shownBody(f), "{ $1 = (); $2 = $1; () }")
    assertEquals(f.locals(1).typeId, typed.unitType)

  test("the value of a variable has its declared type"):
    assertBodyError("let x: int = ()", 2, 14, "mismatched type: expected int, got unit")
    assertBodyError("var x: unit = 1 + 2", 2, 15, "mismatched type: expected unit, got int")
    assertBodyError("let x: number = 1", 2, 8, "number")

  test("a variable without a type needs a value"):
    assertBodyError("let x = return", 2, 9)
    val f = checkSource(inFunction("let x: int = return")).functions(0)
    assertEquals(shownBody(f), "{ $1 = return (); () }")
    assertEquals(f.locals(1).typeId, typed.intType)

  test("no parameter or variable may be never"):
    assertBodyError("let x: never = return", 2, 8, "never")
    assertError(beforeMain("fn f(a: never) { }"), 1, 9, "never")

  test("a variable is unknown before the end of its declaration and after its block"):
    assertBodyError("let x = x", 2, 9, "x")
    assertBodyError("x = 1; var x = 2", 2, 1, "x")
    assertBodyError("{ let x = 1 }\nprint_int(x)", 3, 11, "x")

  test("an inner variable hides the outer one until its block ends"):
    assertEquals(checkedBody("let x = 1\n{ let x = x + 1; print_int(x) }\nprint_int(x)"),
      "{ $1 = 1; { $2 = ($1 + 1); print_int($2) }; print_int($1) }")
    assertEquals(checkedBody("{ let a = 2; print_int(a) }"), "{ { $1 = 2; print_int($1) } }")

  test("blocks side by side have variables of their own"):
    assertEquals(checkedBody("{ let x = 1 }\n{ let x = 2 }"), "{ { $1 = 1; () }; { $2 = 2; () } }")

  test("two variables with the same name in one scope"):
    assertBodyError("let x = 1\nvar x = 2", 3, 5, "x")
    assertBodyError("{ let x = 1; let x = 2 }", 2, 18, "x")
    assertBodyError("let x = 1; let x = missing", 2, 16, "duplicate variable: x")
    // Parameters are in the scope of the body.
    assertBodyError("let a = 2", 2, 5, "a")

  test("a variable hides a function with the same name"):
    assertEquals(checkedBody("let one = one()\nprint_int(one)"), "{ $1 = #1(); print_int($1) }")
    assertBodyError("let one = 1\none()", 3, 1, "variable cannot be called: one")
    assertBodyError("a()", 2, 1, "variable cannot be called: a")
    assertBodyError("(a)()", 2, 1, "variable cannot be called: a")
    assertBodyError("(missing)()", 2, 1, "undefined name: missing")

  test("let _ takes any value and declares nothing"):
    val f = checkSource(inFunction("let _ = one()\nlet _: int = 2\nlet _ = ()\nlet _ = return")).functions(0)
    assertEquals(shownBody(f), "{ #1(); 2; (); return (); () }")
    assertEquals(f.locals.length, 1)
    assertBodyError("let _: int = ()", 2, 14, "expected int, got unit")

  // Assignment

  test("assignment to a var"):
    assertEquals(checkedBody("var x = 1; x = x + 1"), "{ $1 = 1; $1 = ($1 + 1); () }")
    assertEquals(checkedBody("var x = 1; { x = 2 }"), "{ $1 = 1; { $1 = 2; () } }")

  test("every compound assignment"):
    for op <- List("+", "-", "*", "/", "%", "<<", ">>", "&", "^", "|") do
      assertEquals(checkedBody("var x = 1; x " + op + "= a"), "{ $1 = 1; $1 " + op + "= $0; () }")

  test("an assignment has the type of its variable"):
    assertBodyError("var x = 1; x = ()", 2, 16, "expected int, got unit")
    assertBodyError("var x = (); x = 1", 2, 17, "expected unit, got int")
    assertBodyError("var x = 1; x += ()", 2, 17, "expected int, got unit")
    assertEquals(checkedBody("var x = (); x = ()"), "{ $1 = (); $1 = (); () }")

  test("a compound assignment needs an int"):
    assertBodyError("var x = (); x += 1", 2, 13, "expected int, got unit")

  test("only a var can be assigned to"):
    assertBodyError("let x = 1; x = 2", 2, 12, "x")
    assertBodyError("let x = 1; x += 2", 2, 12, "x")
    assertBodyError("a = 2", 2, 1, "a")
    assertBodyError("one = 2", 2, 1, "one")
    assertBodyError("print_int = 2", 2, 1, "print_int")
    assertBodyError("missing = 2", 2, 1, "missing")
    assertBodyError("one() = 2", 2, 1)
    assertBodyError("1 = 2", 2, 1)

  test("the target of an assignment is checked before its value"):
    assertBodyError("a = missing", 2, 1, "a")

  test("let, var and assignments keep their positions"):
    val f = checkSource(inFunction("var x = 1\nx += 2\nlet _ = 3")).functions(0)
    f.body.kind match
      case typed.TypedExprKind.Block(statements, _) =>
        assertEquals(statements.map(s => place(s.pos)).toList, List((2, 5), (3, 3), (4, 5)))
      case _ => fail("the body is not a Block")

  // Blocks

  test("an error covers the whole wrong part"):
    for (body, line, end) <- List(
      ("let x: bool = a + 1", 2, 20),
      ("a + 1; ()", 2, 6),
      ("one(1, 2); ()", 2, 10),
      ("print_int(1, 2); ()", 2, 16),
      ("let x: int = { () }; ()", 2, 18),
      ("var y = 1; let y = 2", 2, 17),
      ("let x: bool = if a == 1 {\n1\n} else {\n2\n}", 3, 2)
    ) do
      val pos = intercept[errors.CompileError](checkSource(inFunction(body))).pos
      assertEquals((pos.endLine, pos.endColumn), (line, end), body)

  test("the last expression is the value of a block"):
    val value = mainValue("{ let x = 1; x + 1 }")
    assertEquals(shown(value), "{ $0 = 1; ($0 + 1) }")
    assertEquals(value.typeId, typed.intType)
    assertEquals(place(value.pos), (2, 8))

  test("a block that does not end in an expression is a unit"):
    assertEquals(checkedBody("let x = { }\nlet y = { var z = 1 }"), "{ $1 = { () }; $3 = { $2 = 1; () }; () }")
    assertBodyError("let x: int = { }", 2, 14, "expected int, got unit")
    assertBodyError("let x: int = { let y = 1 }", 2, 14, "expected int, got unit")

  test("an expected type goes into a block"):
    assertBodyError("let x: int = { 1; () }", 2, 16)
    assertBodyError("let x: int = { { () } }", 2, 18, "expected int, got unit")
    assertBodyError("one() + { () }", 2, 11, "expected int, got unit")

  test("only units may stand alone"):
    assertBodyError("one()\nprint_int(1)", 2, 1, "let _")
    assertBodyError("1 + 2; ()", 2, 1, "let _")
    assertBodyError("{ 1 }; ()", 2, 1, "let _")
    assertEquals(checkedBody("(); { }; f(1); ()"), "{ (); { () }; #0(1); () }")

  // never

  test("a block that contains a never statement is never"):
    val body = checkSource(inFunction("return; ()")).functions(0).body
    assertEquals(body.typeId, typed.neverType)
    assertEquals(shown(mainValue("{ return 1 }")), "{ return 1 }")
    assertEquals(mainValue("{ return 1; let x = 2 }").typeId, typed.neverType)
    assertEquals(mainValue("{ { return 1 }; () }").typeId, typed.neverType)

  test("a last expression after a never statement is an unused value"):
    assertEquals(shown(mainValue("{ return 1; () }")), "{ return 1; () }")
    assertEquals(shown(mainValue("{ return 1; return 2 }")), "{ return 1; return 2 }")
    assertBodyError("return; 1", 2, 9, "this value is never reached")
    assertBodyError("return\n-a", 3, 1, "this value is never reached")
    assertBodyError("let x: int = { return; 1 }", 2, 24, "this value is never reached")
    assertBodyError("return; 1; 2", 2, 9, "this value is never reached")

  test("let and assignments are units, whatever their value"):
    assertError(beforeMain("fn g() -> int { let x: int = return 1 }"), 1, 4)
    assertError(beforeMain("fn g() -> int { var x = 1; x = return 1 }"), 1, 4)

  test("never fits wherever a value is expected"):
    assertEquals(shown(mainValue("one(return 1) + return 2", "fn one(a: int) -> int { a }")),
      "(#1(return 1) + return 2)")
    assertEquals(shown(mainValue("return 1")), "return 1")
    assertEquals(checkedBody("var x = 1; x += return"), "{ $1 = 1; $1 += return (); () }")

  test("operators and calls keep their type when a part is never"):
    assertEquals(mainValue("1 + return 2").typeId, typed.intType)
    assertEquals(mainValue("one(return 1)", "fn one(a: int) -> int { a }").typeId, typed.intType)

  // bool

  // The value of a variable declared without a type.
  def variableValue(expr: String): typed.TypedExpr =
    val f = checkSource(inFunction("let x = " + expr)).functions(0)
    f.body.kind match
      case typed.TypedExprKind.Block(statements, _) =>
        statements(0).kind match
          case typed.TypedStmtKind.Assign(_, _, value) => value
          case _ => fail("not an Assign")
      case _ => fail("the body is not a Block")

  test("bool literals, variables, parameters and results"):
    assertEquals(shown(variableValue("true")), "true")
    assertEquals(variableValue("false").typeId, typed.boolType)
    val f = checkSource(beforeMain("fn g(b: bool) -> bool { var c: bool = b; c = false; c }")).functions(0)
    assertEquals(shownBody(f), "{ $1 = $0; $1 = false; $1 }")
    assertEquals(f.returnType, typed.boolType)

  test("a bool is not an int"):
    assertBodyError("let x: int = true", 2, 14, "expected int, got bool")
    assertBodyError("let x: bool = 1", 2, 15, "expected bool, got int")
    assertBodyError("let x = true + 1", 2, 9, "expected int, got bool")
    assertBodyError("var x = true; x += 1", 2, 15, "expected int, got bool")
    assertBodyError("print_int(a == 1)", 2, 11, "expected int, got bool")
    assertBodyError("let x = -true", 2, 10, "expected int, got bool")
    assertError(beforeMain("fn g() -> bool { return 1 }"), 1, 25, "expected bool, got int")

  test("every comparison of ints is a bool"):
    for op <- List("==", "!=", "<", "<=", ">", ">=") do
      val value = variableValue("a " + op + " 2")
      assertEquals(shown(value), "($0 " + op + " 2)")
      assertEquals(value.typeId, typed.boolType)
      assertEquals(place(value.pos), (2, 9))

  test("== and != also take two bools"):
    assertEquals(shown(variableValue("true == (a < 1)")), "(true == ($0 < 1))")
    assertEquals(variableValue("true != false").typeId, typed.boolType)
    assertEquals(shown(variableValue("{ true } == true")), "({ true } == true)")
    assertBodyError("let x = true == 1", 2, 17, "expected bool, got int")
    assertBodyError("let x = 1 == true", 2, 14, "expected int, got bool")

  test("== does not take units"):
    assertBodyError("let x = () == ()", 2, 9, "unit")
    assertBodyError("let x = { } != ()", 2, 9, "unit")

  test("== takes its type from the first side that is not never"):
    assertEquals(variableValue("(return) == true").typeId, typed.boolType)
    assertEquals(variableValue("(return) == 1").typeId, typed.boolType)
    assertEquals(variableValue("1 == return").typeId, typed.boolType)
    assertEquals(variableValue("(return) == return").typeId, typed.boolType)
    assertBodyError("let x = (return) == ()", 2, 9, "unit")

  test("< and the like only take ints"):
    for op <- List("<", "<=", ">", ">=") do
      assertBodyError("let x = true " + op + " false", 2, 9, "expected int, got bool")
      assertBodyError("let x = 1 " + op + " false", 2, 12 + op.length, "expected int, got bool")

  test("!, && and || take bools"):
    assertEquals(shown(variableValue("!true && a == 1 || false")), "(((!true) && ($0 == 1)) || false)")
    assertEquals(variableValue("!true").typeId, typed.boolType)
    assertEquals(variableValue("true && false").typeId, typed.boolType)
    assertEquals(variableValue("true || false").typeId, typed.boolType)
    assertBodyError("let x = !1", 2, 10, "expected bool, got int")
    assertBodyError("let x = 1 && true", 2, 9, "expected bool, got int")
    assertBodyError("let x = true && 1", 2, 17, "expected bool, got int")
    assertBodyError("let x = 1 || true", 2, 9, "expected bool, got int")
    assertBodyError("let x = true || 1", 2, 17, "expected bool, got int")

  test("&& and || are bools even if their right side is never"):
    assertEquals(variableValue("true && return").typeId, typed.boolType)
    assertEquals(checkedBody("let _ = a == 1 || return"), "{ (($0 == 1) || return ()); () }")
    assertBodyError("a == 1 && return; ()", 2, 1, "let _")
    assertError(beforeMain("fn g(c: bool) -> int { c && return 1 }"), 1, 24, "expected int, got bool")

  // if

  test("an if with an else has the type of its branches"):
    val value = variableValue("if a < 1 { 2 } else { 3 }")
    assertEquals(shown(value), "if ($0 < 1) { 2 } else { 3 }")
    assertEquals(value.typeId, typed.intType)
    assertEquals(place(value.pos), (2, 9))
    assertEquals(variableValue("if true { true } else { false }").typeId, typed.boolType)
    assertEquals(variableValue("if true { } else { }").typeId, typed.unitType)

  test("an if without an else is a unit"):
    assertEquals(checkedBody("if a == 1 { print_int(a) }"), "{ if ($0 == 1) { print_int($0) } else () }")
    assertEquals(variableValue("if true { }").typeId, typed.unitType)
    assertBodyError("if true { 1 }", 2, 11, "expected unit, got int")

  test("a missing else has the position of the if"):
    variableValue("if true { }").kind match
      case typed.TypedExprKind.If(_, _, otherwise) => assertEquals(place(otherwise.pos), (2, 9))
      case _ => fail("expected an If")

  test("else if"):
    assertEquals(shown(variableValue("if true { 1 } else if false { 2 } else { 3 }")),
      "if true { 1 } else if false { 2 } else { 3 }")
    assertBodyError("let x = if true { 1 } else if false { 2 }", 2, 28, "expected int, got unit")

  test("a condition is a bool"):
    assertBodyError("if a { }", 2, 4, "expected bool, got int")
    assertBodyError("if () { }", 2, 4, "expected bool, got unit")
    assertEquals(checkedBody("if (return) { }"), "{ if return () { () } else () }")

  test("an expected type goes into both branches"):
    assertBodyError("let x: int = if true { true } else { 1 }", 2, 24, "expected int, got bool")
    assertBodyError("let x: int = if true { 1 } else { true }", 2, 35, "expected int, got bool")
    assertBodyError("let x: int = if true { 1 } else { }", 2, 33, "expected int, got unit")
    assertBodyError("let x: int = if true { } else { 1 }", 2, 22, "expected int, got unit")
    assertBodyError("let x: int = { if true { 1 } else { { () } } }", 2, 39, "expected int, got unit")
    assertError(beforeMain("fn g() -> int { if true { 1 } else { () } }"), 1, 38, "expected int, got unit")

  test("without an expected type, the first branch decides"):
    assertBodyError("let x = if true { 1 } else { true }", 2, 30, "expected int, got bool")
    assertBodyError("let x = if true { true } else { 1 }", 2, 33, "expected bool, got int")

  test("if a value is expected, a missing else is reported at the if"):
    assertBodyError("let x: int = if true { 1 }", 2, 14, "expected int, got unit")
    assertError(beforeMain("fn g(c: bool) -> int { if c { return 1 } }"), 1, 24, "expected int, got unit")
    assertBodyError("let x = 1 + if true { 2 }", 2, 13, "expected int, got unit")

  test("a never branch takes the type of the other one"):
    assertEquals(variableValue("if true { return } else { 1 }").typeId, typed.intType)
    assertEquals(variableValue("if true { 1 } else { return }").typeId, typed.intType)
    assertEquals(shownBody(checkSource(beforeMain("fn g(c: bool) -> int { if c { return 1 }; 2 }")).functions(0)),
      "{ if $0 { return 1 } else (); 2 }")

  test("an if is never only if both branches are"):
    val both = "fn g(c: bool) -> int { if c { return 1 } else { return 2 } }"
    assertEquals(checkSource(beforeMain(both)).functions(0).body.typeId, typed.neverType)
    assertEquals(checkedBody("if true { return } else { return }; ()"),
      "{ if true { return () } else { return () }; () }")
    assertBodyError("let x = if true { return } else { return }", 2, 9)
    assertBodyError("if true { return }; 1", 2, 21, "expected unit, got int")

  test("only a unit or never if may stand alone"):
    assertBodyError("if true { 1 } else { 2 }; ()", 2, 1, "let _")

  test("variables of a branch end with it"):
    assertBodyError("if true { let x = 1 } else { print_int(x) }", 2, 40, "x")
    assertEquals(checkedBody("if true { let x = 1 } else { let x = 2 }"),
      "{ if true { $1 = 1; () } else { $2 = 2; () } }")

  // Loops

  test("a while is a unit"):
    assertEquals(checkedBody("var i = 0\nwhile i < a { i += 1 }"), "{ $1 = 0; while ($1 < $0) { $1 += 1; () } }")
    val value = variableValue("while a == 1 { }")
    assertEquals(value.typeId, typed.unitType)
    assertEquals(place(value.pos), (2, 9))
    assertBodyError("let x: int = while a == 1 { }", 2, 14, "expected int, got unit")

  test("the condition of a while is a bool and its body a unit"):
    assertBodyError("while a { }", 2, 7, "expected bool, got int")
    assertBodyError("while true { 1 }", 2, 14, "expected unit, got int")
    assertBodyError("while true { a }", 2, 14, "expected unit, got int")

  test("while true without a break is never"):
    assertEquals(checkedBody("while true { }; ()"), "{ while true { () }; () }")
    assertEquals(shownBody(checkSource(beforeMain("fn g() -> int { while true { return 1 } }")).functions(0)),
      "{ while true { return 1 } }")
    assertEquals(shownBody(checkSource(beforeMain("fn g() -> int { while (true) { continue } }")).functions(0)),
      "{ while true { continue } }")
    assertBodyError("let x = while true { }", 2, 9)

  test("only the literal true makes a loop endless"):
    assertError(beforeMain("fn g() -> int { while !false { } }"), 1, 17, "expected int, got unit")
    assertError(beforeMain("fn g() -> int { while 1 == 1 { } }"), 1, 17, "expected int, got unit")

  test("any break of the loop makes it a unit"):
    assertError(beforeMain("fn g() -> int { while true { break } }"), 1, 17, "expected int, got unit")
    assertError(beforeMain("fn g() -> int { while true { return 1; break } }"), 1, 17, "expected int, got unit")
    assertError(beforeMain("fn g() -> int { while true { if false { { break } } } }"), 1, 17, "expected int, got unit")

  test("the break of an inner loop does not end the outer one"):
    assertEquals(checkSource(beforeMain("fn g() -> int { while true { while true { break } } }")).functions(0).body.typeId,
      typed.neverType)
    // The outer loop has its break after the inner loop.
    assertError(beforeMain("fn g() -> int { while true { while true { }; break } }"), 1, 17, "expected int, got unit")

  test("a break in a condition belongs to the loop outside"):
    assertError(beforeMain("fn g() -> int { while true { while break { } } }"), 1, 17, "expected int, got unit")
    assertBodyError("while (break) { }", 2, 7, "break")

  test("break and continue are never"):
    assertEquals(checkedBody("while a == 1 { let x: int = break; continue; () }"),
      "{ while ($0 == 1) { $1 = break; continue; () } }")
    assertEquals(checkedBody("while true { let x = if a == 1 { break } else { 2 } }"),
      "{ while true { $1 = if ($0 == 1) { break } else { 2 }; () } }")

  test("break and continue need a loop"):
    assertBodyError("break", 2, 1, "break outside a loop")
    assertBodyError("while a == 1 { }; continue", 2, 19, "continue outside a loop")
    assertBodyError("if true { break }", 2, 11, "break outside a loop")

  // never, panic and exit

  test("a function may return never"):
    val f = checkSource(beforeMain("fn g() -> never { g() }")).functions(0)
    assertEquals(f.returnType, typed.neverType)
    assertEquals(shownBody(f), "{ #0() }")
    assertEquals(shownBody(checkSource("fn g() -> never { while true { } }\nfn main() -> int { g() }").functions(1)),
      "{ #0() }")
    assertEquals(checkedBody("stop(); ()", "\nfn stop() -> never { stop() }"), "{ #3(); () }")

  test("a never function must not end"):
    assertError(beforeMain("fn g() -> never { }"), 1, 4, "function must not end: g")
    assertError(beforeMain("fn g() -> never { print_int(1) }"), 1, 19, "expected never, got unit")
    assertError(beforeMain("fn g() -> never { 1 }"), 1, 19, "expected never, got int")
    assertError(beforeMain("fn g() -> never { return }"), 1, 19, "expected never, got unit")
    assertError(beforeMain("fn g(c: bool) -> never { if c { g(c) } }"), 1, 26, "expected never, got unit")
    assertEquals(shownBody(checkSource(beforeMain("fn g() -> never { return g() }")).functions(0)), "{ return #0() }")

  test("main cannot be a never"):
    assertError("fn main() -> never { while true { } }", 1, 4, "main")

  test("panic takes a string literal and is never"):
    val call = lastValue(checkSource(inFunction("  panic(\"a b\")")).functions(0))
    assertEquals(shown(call), "panic(a b)")
    assertEquals(call.typeId, typed.neverType)
    assertEquals(place(call.pos), (2, 3))
    assertBodyError("panic(1)", 2, 7, "string literal")
    assertBodyError("panic({ \"a\" })", 2, 7, "string literal")
    assertBodyError("panic(missing)", 2, 7, "string literal")
    assertBodyError("panic()", 2, 1, "panic")
    assertBodyError("panic(\"a\", \"b\")", 2, 1, "panic")

  test("panic fits wherever a value is expected"):
    assertEquals(shown(mainValue("if one() < 0 { panic(\"x\") } else { 1 }", one)),
      "if (#1() < 0) { panic(x) } else { 1 }")
    assertEquals(variableValue("panic(\"x\") == 1").typeId, typed.boolType)

  test("strings are errors anywhere else"):
    assertBodyError("let x = \"a\"", 2, 9, "string")
    assertBodyError("print_int(\"a\")", 2, 11, "string")
    assertBodyError("\"a\"; ()", 2, 1, "string")
    assertBodyError("let x = a == \"a\"", 2, 14, "string")

  test("exit takes an int and is never"):
    val call = lastValue(checkSource(inFunction("exit(a + 1)")).functions(0))
    assertEquals(shown(call), "exit(($0 + 1))")
    assertEquals(call.typeId, typed.neverType)
    assertBodyError("exit(true)", 2, 6, "expected int, got bool")
    assertBodyError("exit()", 2, 1, "exit")

  test("panic and exit are built in, like print_int"):
    for name <- List("panic", "exit") do
      assertError(beforeMain("fn " + name + "() { }"), 1, 4, name)
      assertBodyError("let x = " + name, 2, 9, name)
      assertBodyError(name + " = 1", 2, 1, name)
      assertEquals(checkedBody("let " + name + " = 1; let x = " + name), "{ $1 = 1; $2 = $1; () }")

  // Return types

  test("a function without -> returns a unit"):
    val f = checkSource(inFunction("return")).functions(0)
    assertEquals(f.returnType, typed.unitType)
    assertEquals(shownBody(f), "{ return () }")
    assertEquals(checkedBody(""), "{ () }")
    assertEquals(checkedBody("return ()"), "{ return () }")
    assertEquals(shownBody(checkSource(beforeMain("fn g() -> unit { }")).functions(0)), "{ () }")

  test("a missing value is where the return is"):
    lastValue(checkSource(inFunction("  return")).functions(0)).kind match
      case typed.TypedExprKind.Return(value) => assertEquals(place(value.pos), (2, 3))
      case _ => fail("expected a Return")

  test("return has the function's type"):
    assertBodyError("return 1", 2, 8, "expected unit, got int")
    assertError(beforeMain("fn g() -> int { return }"), 1, 17, "expected int, got unit")
    assertError(beforeMain("fn g() -> int { return () }"), 1, 24, "expected int, got unit")
    assertError(beforeMain("fn g() -> int { { return () }; 1 }"), 1, 26, "expected int, got unit")

  test("the last expression of a function has the function's type"):
    assertEquals(shownBody(checkSource(beforeMain("fn g(a: int) -> int { a }")).functions(0)), "{ $0 }")
    assertBodyError("1", 2, 1, "expected unit, got int")
    assertError(beforeMain("fn g() -> int { () }"), 1, 17, "expected int, got unit")

  test("arguments and operands have the right type"):
    assertBodyError("f(())", 2, 3, "expected int, got unit")
    assertBodyError("let _ = 1 + ()", 2, 13, "expected int, got unit")
    assertBodyError("let _ = f(1) + 1", 2, 9, "expected int, got unit")
    assertBodyError("let _ = -()", 2, 10, "expected int, got unit")

  test("main returns an int"):
    assertError("\nfn main() { }", 2, 4, "main")
    assertError("\nfn main() -> unit { }", 2, 4, "main")

  // print_int

  test("print_int takes an int and returns a unit"):
    val call = lastValue(checkSource(inFunction("print_int(a + 1)")).functions(0))
    assertEquals(shown(call), "print_int(($0 + 1))")
    assertEquals(call.typeId, typed.unitType)
    assertEquals(place(call.pos), (2, 1))
    assertBodyError("print_int(())", 2, 11, "expected int, got unit")
    assertBodyError("print_int()", 2, 1, "print_int")
    assertBodyError("print_int(1, 2)", 2, 1, "print_int")

  test("print_int is not a value"):
    assertBodyError("let x = print_int", 2, 9, "print_int")

  test("a program cannot define print_int, but a local may hide it"):
    assertError(beforeMain("fn print_int(n: int) { }"), 1, 4, "print_int")
    assertEquals(checkedBody("let print_int = 1; let x = print_int"), "{ $1 = 1; $2 = $1; () }")
    assertBodyError("let print_int = 1; print_int(1)", 2, 20, "variable cannot be called: print_int")

  // Bodies

  test("a missing value is an error at the function's name"):
    assertError(beforeMain("fn empty() -> int { }"), 1, 4)
    assertError(beforeMain("fn empty() -> int { ; }"), 1, 4)
    assertError(beforeMain("fn empty() -> int { let x = 1 }"), 1, 4, "missing return value: empty")

  test("statements after a return are kept and checked"):
    val source = beforeMain("fn f() -> int { return 1; return 2 }")
    assertEquals(shownBody(checkSource(source).functions(0)), "{ return 1; return 2 }")
    assertError(beforeMain("fn f() -> int { return 1; return missing }"), 1, 34, "missing")
