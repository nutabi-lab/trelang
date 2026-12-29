class LowerTest extends munit.FunSuite:
  def checkSource(source: String): typed.TypedProgram = checker.check(parser.parse(lexer.lex(source, 0)), 0)

  def lowerSource(source: String): ir.Program = lower.lower(checkSource(source))

  // Compares the printed program, ignoring indentation in expected.
  def assertLowers(source: String, expected: String)(using munit.Location): Unit =
    val out = StringBuilder()
    irprinter.printProgram(out, lowerSource(source))
    val lines = out.toString.linesIterator.map(_.trim).toList
    assertEquals(lines, expected.trim.linesIterator.map(_.trim).toList)

  // main is function 0 and has no parameters. The others are declared after it.
  val others = "\nfn one() -> int { return 1 }\nfn two() -> int { return 2 }" +
    "\nfn add(a: int, b: int) -> int { return a + b }"

  // Compares only main's lines: its header, the block label and the body.
  def assertMain(expr: String, expected: String)(using munit.Location): Unit =
    val program = lowerSource("fn main() -> int { return " + expr + " }" + others)
    val out = StringBuilder()
    irprinter.printProgram(out, program)
    val lines = out.toString.linesIterator.map(_.trim).toList
    val main = lines.head :: lines.tail.takeWhile(line => !line.startsWith("fn "))
    assertEquals(main, "fn main() -> int" :: "b0:" :: expected.trim.linesIterator.map(_.trim).toList)

  // Compares main's lines when its body is the given statements.
  def assertBody(body: String, expected: String)(using munit.Location): Unit =
    assertFunction("fn main() -> int {\n" + body + "\n}", expected)

  // The function is the first one of the program.
  def assertFunction(function: String, expected: String)(using munit.Location): Unit =
    val main = if function.startsWith("fn main(") then "" else "\nfn main() -> int { 0 }"
    val out = StringBuilder()
    irprinter.printProgram(out, lowerSource(function + main + others))
    val lines = out.toString.linesIterator.map(_.trim).toList.tail
    assertEquals(lines.takeWhile(line => !line.startsWith("fn ")),
      "b0:" :: expected.trim.linesIterator.map(_.trim).toList)

  def place(pos: errors.Pos): (Int, Int) = (pos.line, pos.column)

  test("a literal gets a temporary"):
    assertMain("42", """
      t0: int = 42
      return t0
    """)

  test("the largest literal keeps its value"):
    assertMain("9223372036854775807", """
      t0: int = 9223372036854775807
      return t0
    """)

  test("a parameter is its own temporary"):
    assertLowers("fn second(a: int, b: int) -> int { return b }\nfn main() -> int { return 0 }", """
      fn second(t0: int, t1: int) -> int
      b0:
      return t1
      fn main() -> int
      b0:
      t0: int = 0
      return t0
    """)

  test("new temporaries follow the parameters"):
    assertLowers("fn f(a: int, b: int) -> int { return a + b + a }\nfn main() -> int { return 0 }", """
      fn f(t0: int, t1: int) -> int
      b0:
      t2: int = t0 + t1
      t3: int = t2 + t0
      return t3
      fn main() -> int
      b0:
      t0: int = 0
      return t0
    """)

  test("the left operand comes first"):
    assertMain("one() + two()", """
      t0: int = one()
      t1: int = two()
      t2: int = t0 + t1
      return t2
    """)

  test("the left operand comes first when the right one is nested"):
    assertMain("one() + (two() + 3)", """
      t0: int = one()
      t1: int = two()
      t2: int = 3
      t3: int = t1 + t2
      t4: int = t0 + t3
      return t4
    """)

  test("every binary operator"):
    for op <- List("+", "-", "*", "/", "%", "<<", ">>", "&", "^", "|") do
      assertMain("one() " + op + " two()", """
        t0: int = one()
        t1: int = two()
        t2: int = t0 """ + op + """ t1
        return t2
      """)

  test("a negated value is subtracted from 0"):
    assertMain("-one()", """
      t0: int = 0
      t1: int = one()
      t2: int = t0 - t1
      return t2
    """)

  test("arguments are evaluated and passed left to right"):
    assertMain("add(one(), two())", """
      t0: int = one()
      t1: int = two()
      t2: int = add(t0, t1)
      return t2
    """)

  test("each argument is finished before the next"):
    assertMain("add(add(1, 2), add(3, 4))", """
      t0: int = 1
      t1: int = 2
      t2: int = add(t0, t1)
      t3: int = 3
      t4: int = 4
      t5: int = add(t3, t4)
      t6: int = add(t2, t5)
      return t6
    """)

  test("main can be called"):
    assertLowers("fn main() -> int { return again() }\nfn again() -> int { return main() }", """
      fn main() -> int
      b0:
      t0: int = again()
      return t0
      fn again() -> int
      b0:
      t0: int = main()
      return t0
    """)

  test("statements after the first return are dropped"):
    assertLowers("fn main() -> int {\nreturn 1\nreturn 2 + 3\n}", """
      fn main() -> int
      b0:
      t0: int = 1
      return t0
    """)

  // Locals come before all other temporaries.
  test("a let is copied once and read directly"):
    assertBody("let x = 1\nx", """
      t1: int = 1
      t0: int = t1
      return t0
    """)

  test("a var is copied each time it is read"):
    assertBody("var x = 1\nx + x", """
      t1: int = 1
      t0: int = t1
      t2: int = t0
      t3: int = t0
      t4: int = t2 + t3
      return t4
    """)

  test("an assignment copies into the var"):
    assertBody("var x = 1\nx = one()\nx", """
      t1: int = 1
      t0: int = t1
      t2: int = one()
      t0: int = t2
      t3: int = t0
      return t3
    """)

  test("a compound assignment reads, evaluates, computes, then stores"):
    assertBody("var x = 1\nx -= one()\nx", """
      t1: int = 1
      t0: int = t1
      t2: int = t0
      t3: int = one()
      t4: int = t2 - t3
      t0: int = t4
      t5: int = t0
      return t5
    """)

  test("a change in the right operand does not affect the left one"):
    assertBody("var x = 1\nx + { x = 5; x }", """
      t1: int = 1
      t0: int = t1
      t2: int = t0
      t3: int = 5
      t0: int = t3
      t4: int = t0
      t5: int = t2 + t4
      return t5
    """)
    assertBody("var x = 1\nx += { x = 5; x }\n0", """
      t1: int = 1
      t0: int = t1
      t2: int = t0
      t3: int = 5
      t0: int = t3
      t4: int = t0
      t5: int = t2 + t4
      t0: int = t5
      t6: int = 0
      return t6
    """)

  test("variables with the same name have temporaries of their own"):
    assertBody("let x = 1\n{ let x = 2 }\nx", """
      t2: int = 1
      t0: int = t2
      t3: int = 2
      t1: int = t3
      t4: unit = ()
      return t0
    """)

  test("variables follow the parameters"):
    assertFunction("fn f(a: int) -> int { let b = a; b }", """
      t1: int = t0
      return t1
    """)

  test("let _ only evaluates its value"):
    assertBody("let _ = one()\n2", """
      t0: int = one()
      t1: int = 2
      return t1
    """)

  test("print_int prints, then gives a unit"):
    assertBody("print_int(one())\n0", """
      t0: int = one()
      print_int(t0)
      t1: unit = ()
      t2: int = 0
      return t2
    """)

  test("a function without a value returns a unit"):
    assertFunction("fn f() { }", """
      t0: unit = ()
      return t0
    """)
    assertFunction("fn f() { return }", """
      t0: unit = ()
      return t0
    """)
    assertFunction("fn f() { f() }", """
      t0: unit = f()
      return t0
    """)

  test("nothing after a return is kept"):
    assertBody("return one()\nprint_int(1)\n2", """
      t0: int = one()
      return t0
    """)
    assertBody("{ return one(); print_int(1) }\nreturn 2", """
      t0: int = one()
      return t0
    """)

  test("a return inside an expression drops the rest of it"):
    assertBody("one() + return two()", """
      t0: int = one()
      t1: int = two()
      return t1
    """)
    assertBody("add(return one(), two())", """
      t0: int = one()
      return t0
    """)
    assertBody("let x: int = return 1\nx", """
      t1: int = 1
      return t1
    """)
    assertBody("return return 1", """
      t0: int = 1
      return t0
    """)

  test("assignments are at their statement"):
    val program = lowerSource("fn main() -> int {\nvar x = 1\nx += 2\nx\n}")
    val instructions = program.functions(0).blocks(0).instructions
    // The 1 and its copy; the read, the 2, the sum and its copy; the last read.
    assertEquals(instructions.map(i => place(i.pos)).toList,
      List((2, 9), (2, 1), (3, 3), (3, 6), (3, 3), (3, 3), (4, 1)))

  test("print_int is at its call"):
    val program = lowerSource("fn main() -> int {\n  print_int(1)\n0\n}")
    val instructions = program.functions(0).blocks(0).instructions
    assertEquals(instructions.map(i => place(i.pos)).toList, List((2, 13), (2, 3), (2, 3), (3, 1)))

  test("an instruction keeps its expression's position"):
    val program = lowerSource("fn main() -> int {\nreturn 1 +\n  main()\n}")
    val instructions = program.functions(0).blocks(0).instructions
    // The literal, the call at its callee, then the addition at its +.
    assertEquals(instructions.map(i => place(i.pos)).toList, List((2, 8), (3, 3), (2, 10)))

  test("every temporary has a type"):
    val function = lowerSource("fn f(a: int) -> int { return a + 1 }\nfn main() -> int { return 0 }").functions(0)
    assertEquals(function.paramCount, 1)
    assertEquals(function.tempTypes.toList, List(typed.intType, typed.intType, typed.intType))

  test("the typed tree is not changed"):
    val program = checkSource("fn f(a: int) -> int { return a + 1 }\nfn main() -> int { return 0 }")
    lower.lower(program)
    assertEquals(program.functions(0).locals.toList, List(typed.LocalVar(typed.intType, false)))
