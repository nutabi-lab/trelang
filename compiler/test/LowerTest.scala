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
    assertBody("return one()\nprint_int(1)\nreturn 2", """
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

  // bool and if

  test("bool literals, ! and comparisons"):
    assertFunction("fn f(a: int) -> bool { let b = !true; a < 1 }", """
      t2: bool = true
      t3: bool = !t2
      t1: bool = t3
      t4: int = 1
      t5: bool = t0 < t4
      return t5
    """)
    assertFunction("fn f() -> bool { false }", """
      t0: bool = false
      return t0
    """)

  // The labels of an if are its body, its else and what follows, in this order.
  test("both branches of an if copy into one temporary"):
    assertFunction("fn f(c: bool) -> int { if c { 1 } else { 2 } }", """
      branch t0, b1, b2
      b1:
      t2: int = 1
      t1: int = t2
      jump b3
      b2:
      t3: int = 2
      t1: int = t3
      jump b3
      b3:
      return t1
    """)

  test("a missing else gives a unit"):
    assertFunction("fn f(c: bool) { if c { print_int(1) } }", """
      branch t0, b1, b2
      b1:
      t2: int = 1
      print_int(t2)
      t3: unit = ()
      t1: unit = t3
      jump b3
      b2:
      t4: unit = ()
      t1: unit = t4
      jump b3
      b3:
      return t1
    """)

  test("a branch that returns does not jump"):
    assertFunction("fn f(c: bool) -> int { if c { return 1 } else { 2 } }", """
      branch t0, b1, b2
      b1:
      t2: int = 1
      return t2
      b2:
      t3: int = 2
      t1: int = t3
      jump b3
      b3:
      return t1
    """)

  test("nothing follows an if whose branches both return"):
    assertFunction("fn f(c: bool) -> int { if c { return 1 } else { return 2 }; print_int(3) }", """
      branch t0, b1, b2
      b1:
      t2: int = 1
      return t2
      b2:
      t3: int = 2
      return t3
    """)

  test("nothing of an if after a return is kept"):
    assertFunction("fn f(c: bool) -> int { return 1; if c { print_int(2) } else { print_int(3) } }", """
      t1: int = 1
      return t1
    """)

  // The outer if takes labels 1 to 3 before its else is lowered.
  test("an if in an else"):
    assertFunction("fn f(c: bool, d: bool) -> int { if c { 1 } else if d { 2 } else { 3 } }", """
      branch t0, b1, b2
      b1:
      t3: int = 1
      t2: int = t3
      jump b3
      b2:
      branch t1, b4, b5
      b4:
      t5: int = 2
      t4: int = t5
      jump b6
      b5:
      t6: int = 3
      t4: int = t6
      jump b6
      b6:
      t2: int = t4
      jump b3
      b3:
      return t2
    """)

  // The labels are the right side and what follows.
  test("&& skips its right side if the left one is false"):
    assertFunction("fn f(a: bool, b: bool) -> bool { a && b }", """
      t2: bool = t0
      branch t0, b1, b2
      b1:
      t2: bool = t1
      jump b2
      b2:
      return t2
    """)

  test("|| skips its right side if the left one is true"):
    assertFunction("fn f(a: bool, b: bool) -> bool { a || b }", """
      t2: bool = t0
      branch t0, b2, b1
      b1:
      t2: bool = t1
      jump b2
      b2:
      return t2
    """)

  test("a return on the right of && leaves the way around it"):
    assertFunction("fn f(a: bool) -> int { let _ = a && return 1; 2 }", """
      t1: bool = t0
      branch t0, b1, b2
      b1:
      t2: int = 1
      return t2
      b2:
      t3: int = 2
      return t3
    """)

  test("an operand is evaluated before an if on its right"):
    assertFunction("fn f(c: bool) -> int { one() + if c { 1 } else { 2 } }", """
      t1: int = one()
      branch t0, b1, b2
      b1:
      t3: int = 1
      t2: int = t3
      jump b3
      b2:
      t4: int = 2
      t2: int = t4
      jump b3
      b3:
      t5: int = t1 + t2
      return t5
    """)

  test("copies out of branches are at the if, those of && and || at the start"):
    val program = lowerSource("fn main() -> int {\nlet x = true && false\nif x { 1 } else { 2 }\n}")
    val blocks = program.functions(0).blocks
    def places(block: Int): List[(Int, Int)] = blocks(block).instructions.map(i => place(i.pos)).toList
    // true and the copy of it; false and the copy of it; x; then each branch.
    assertEquals(places(0), List((2, 9), (2, 9)))
    assertEquals(places(1), List((2, 17), (2, 9)))
    assertEquals(places(2), List((2, 5)))
    assertEquals(places(3), List((3, 8), (3, 1)))
    assertEquals(places(4), List((3, 19), (3, 1)))

  // Loops, never, panic and exit

  // The labels of a loop are its condition, its body and what follows, in this order.
  test("a while tests its condition before each round"):
    assertFunction("fn f(n: int) { var i = 0; while i < n { i += 1 } }", """
      t2: int = 0
      t1: int = t2
      jump b1
      b1:
      t3: int = t1
      t4: bool = t3 < t0
      branch t4, b2, b3
      b2:
      t5: int = t1
      t6: int = 1
      t7: int = t5 + t6
      t1: int = t7
      t8: unit = ()
      jump b1
      b3:
      t9: unit = ()
      return t9
    """)

  test("an endless loop has no branch and nothing after it"):
    assertFunction("fn f() -> never { while true { print_int(1) } }", """
      jump b1
      b1:
      t0: int = 1
      print_int(t0)
      t1: unit = ()
      jump b1
    """)

  test("break jumps out of the loop"):
    assertFunction("fn f(c: bool) -> int { while true { if c { break } }; 1 }", """
      jump b1
      b1:
      t1: bool = true
      branch t1, b2, b3
      b2:
      branch t0, b4, b5
      b4:
      jump b3
      b5:
      t4: unit = ()
      t2: unit = t4
      jump b6
      b6:
      jump b1
      b3:
      t5: unit = ()
      t6: int = 1
      return t6
    """)

  test("continue jumps to the condition, and nothing after it is kept"):
    assertFunction("fn f(c: bool) { while c { continue; print_int(1) } }", """
      jump b1
      b1:
      branch t0, b2, b3
      b2:
      jump b1
      b3:
      t4: unit = ()
      return t4
    """)

  test("after an inner loop, break means the outer one again"):
    assertFunction("fn f(c: bool) { while c { while c { break }; break } }", """
      jump b1
      b1:
      branch t0, b2, b3
      b2:
      jump b4
      b4:
      branch t0, b5, b6
      b5:
      jump b6
      b6:
      t2: unit = ()
      jump b3
      b3:
      t4: unit = ()
      return t4
    """)

  test("after an inner loop, continue means the outer one again"):
    assertFunction("fn f(c: bool) { while c { while c { break }; continue } }", """
      jump b1
      b1:
      branch t0, b2, b3
      b2:
      jump b4
      b4:
      branch t0, b5, b6
      b5:
      jump b6
      b6:
      t2: unit = ()
      jump b1
      b3:
      t4: unit = ()
      return t4
    """)

  test("a break in a condition leaves the loop outside"):
    assertFunction("fn f(c: bool) { while c { while (break) { print_int(1) } } }", """
      jump b1
      b1:
      branch t0, b2, b3
      b2:
      jump b4
      b4:
      jump b3
      b3:
      t5: unit = ()
      return t5
    """)

  test("nothing follows a panic"):
    assertFunction("fn f(c: bool) -> int { if c { panic(\"no\"); print_int(1) }; 1 }", """
      branch t0, b1, b2
      b1:
      panic("no")
      unreachable
      b2:
      t5: unit = ()
      t1: unit = t5
      jump b3
      b3:
      t6: int = 1
      return t6
    """)

  test("the message of a panic prints with its escapes"):
    assertBody("panic(\"a\\n\\\"b\")", """
      panic("a\n\"b")
      unreachable
    """)

  test("nothing follows an exit"):
    assertBody("exit(3); print_int(1)", """
      t0: int = 3
      exit(t0)
      unreachable
    """)

  test("nothing follows a call to a never function"):
    assertFunction("fn f() -> int { stop() + one() }\nfn stop() -> never { stop() }", """
      t0: never = stop()
      unreachable
    """)

  test("panic, exit and the end of a loop have their expression's position"):
    val program = lowerSource("fn main() -> int {\nwhile false { panic(\"a\") }\nexit(1)\n}")
    val places = program.functions(0).blocks.map(b => b.instructions.map(i => place(i.pos)).toList).toList
    assertEquals(places, List(Nil, List((2, 7)), List((2, 15)), List((2, 1), (3, 6), (3, 1))))

  test("assignments are at their statement"):
    val program = lowerSource("fn main() -> int {\nvar x = 1\nx += 2\nx\n}")
    val instructions = program.functions(0).blocks(0).instructions
    // The 1 and its copy; the read, the 2, the sum and its copy; the last read.
    assertEquals(instructions.map(i => place(i.pos)).toList,
      List((2, 9), (2, 5), (3, 3), (3, 6), (3, 3), (3, 3), (4, 1)))

  test("print_int is at its call"):
    val program = lowerSource("fn main() -> int {\n  print_int(1)\n0\n}")
    val instructions = program.functions(0).blocks(0).instructions
    assertEquals(instructions.map(i => place(i.pos)).toList, List((2, 13), (2, 3), (2, 3), (3, 1)))

  test("an instruction keeps its expression's position"):
    val program = lowerSource("fn main() -> int {\nreturn 1 +\n  main()\n}")
    val instructions = program.functions(0).blocks(0).instructions
    // The literal, the call at its callee, then the addition at its +.
    assertEquals(instructions.map(i => place(i.pos)).toList, List((2, 8), (3, 3), (2, 10)))

  test("a panic of an operator is at its symbol, not at the start of the expression"):
    val program = lowerSource("fn main() -> int {\n1 + 2 + 3\n}")
    val positions = program.functions(0).blocks(0).instructions.map(_.pos)
    assertEquals(positions(2), errors.Pos(0, 2, 3, 2, 4))
    assertEquals(positions(4), errors.Pos(0, 2, 7, 2, 8))

  test("a panic of something in parentheses is not at the parentheses"):
    for (expression, index) <- List(("panic(\"a\")", 0), ("exit(1)", 1), ("-1 - 1", 2), ("-main()", 2)) do
      val program = lowerSource("fn main() -> int {\n(\n  " + expression + ")\n}")
      assertEquals(place(program.functions(0).blocks(0).instructions(index).pos),
        (3, if expression == "-1 - 1" then 6 else 3), expression)

  test("panic and exit are at their name, also with parentheses around it"):
    for (call, index, line, column) <- List(
      ("(panic)(\"a\")", 0, 2, 2), ("((exit))(1)", 1, 2, 3), ("(\n panic)(\"a\")", 0, 3, 2), ("((exit)(1))", 1, 2, 3)
    ) do
      val program = lowerSource("fn main() -> int {\n" + call + "\n}")
      assertEquals(place(program.functions(0).blocks(0).instructions(index).pos), (line, column), call)

  test("every temporary has a type"):
    val function = lowerSource("fn f(a: int) -> int { return a + 1 }\nfn main() -> int { return 0 }").functions(0)
    assertEquals(function.paramCount, 1)
    assertEquals(function.tempTypes.toList, List(typed.intType, typed.intType, typed.intType))

  test("the typed tree is not changed"):
    val program = checkSource("fn f(a: int) -> int { return a + 1 }\nfn main() -> int { return 0 }")
    lower.lower(program)
    assertEquals(program.functions(0).locals.toList, List(typed.LocalVar(typed.intType, false)))
