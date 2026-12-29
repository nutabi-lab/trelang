import scala.collection.mutable.ArrayBuffer

class CGenTest extends munit.FunSuite:
  def generated(source: String, path: String = "a.tre"): String = compiler.compile(source, path)

  // Lines without indentation, leaving out empty ones.
  def linesOf(text: String): List[String] =
    text.linesIterator.map(_.trim).filter(line => !line.isEmpty).toList

  def assertGenerates(source: String, expected: String)(using munit.Location): Unit =
    assertEquals(linesOf(generated(source)), linesOf(expected))

  // The file argument of rt_panic, as it is written in C.
  def panicPath(path: String): String =
    val c = generated("fn main() -> int { return 1 + 2 }", path)
    val start = c.indexOf("rt_panic(") + "rt_panic(".length
    c.substring(start, c.indexOf(", 1, 29, ", start))

  // What `return a OP b` becomes, with a in t0 and b in t1. The operator is at 1:40.
  def assertOperator(op: String, expected: String)(using munit.Location): Unit =
    val c = generated("fn f(a: int, b: int) -> int { return a " + op + " b }\nfn main() -> int { return 0 }")
    val body = linesOf(c).dropWhile(_ != "int64_t t2;").drop(1).takeWhile(_ != "return t2;")
    assertEquals(body, linesOf(expected))

  test("a whole program"):
    assertGenerates("fn add(a: int, b: int) -> int {\n    return a + b\n}\nfn main() -> int {\n    return add(40, 2)\n}", """
      #include "tre_runtime.h"

      int64_t tre_add(int64_t t0, int64_t t1);
      int64_t tre_main(void);

      int64_t tre_add(int64_t t0, int64_t t1) {
          int64_t t2;
          if (__builtin_add_overflow(t0, t1, &t2))
              rt_panic("a.tre", 2, 14, "integer overflow");
          return t2;
      }

      int64_t tre_main(void) {
          int64_t t0;
          int64_t t1;
          int64_t t2;
          t0 = 40;
          t1 = 2;
          t2 = tre_add(t0, t1);
          return t2;
      }
    """)

  test("prototypes come first, so a function can be called before it is declared"):
    assertGenerates("fn main() -> int { return seven() }\nfn seven() -> int { return 7 }", """
      #include "tre_runtime.h"
      int64_t tre_main(void);
      int64_t tre_seven(void);
      int64_t tre_main(void) {
          int64_t t0;
          t0 = tre_seven();
          return t0;
      }
      int64_t tre_seven(void) {
          int64_t t0;
          t0 = 7;
          return t0;
      }
    """)

  test("a parameter is not declared again"):
    assertGenerates("fn id(a: int) -> int { return a }\nfn main() -> int { return 0 }", """
      #include "tre_runtime.h"
      int64_t tre_id(int64_t t0);
      int64_t tre_main(void);
      int64_t tre_id(int64_t t0) {
          return t0;
      }
      int64_t tre_main(void) {
          int64_t t0;
          t0 = 0;
          return t0;
      }
    """)

  test("the largest literal keeps its value"):
    val c = generated("fn main() -> int { return 9223372036854775807 }")
    assert(linesOf(c).contains("t0 = 9223372036854775807;"), c)

  // C has no literal for it: -9223372036854775808 is a - and a number that is too large.
  test("the smallest literal is INT64_MIN"):
    val c = generated("fn main() -> int { return -9223372036854775808 }")
    assert(linesOf(c).contains("t0 = INT64_MIN;"), c)

  test("other negative literals are plain numbers"):
    val c = generated("fn main() -> int { return -9223372036854775807 }")
    assert(linesOf(c).contains("t0 = -9223372036854775807;"), c)

  test("+, - and * check for overflow"):
    assertOperator("+", """
      if (__builtin_add_overflow(t0, t1, &t2))
          rt_panic("a.tre", 1, 40, "integer overflow");
    """)
    assertOperator("-", """
      if (__builtin_sub_overflow(t0, t1, &t2))
          rt_panic("a.tre", 1, 40, "integer overflow");
    """)
    assertOperator("*", """
      if (__builtin_mul_overflow(t0, t1, &t2))
          rt_panic("a.tre", 1, 40, "integer overflow");
    """)

  test("/ and % check for zero, then for overflow"):
    for op <- List("/", "%") do
      assertOperator(op, """
        if (t1 == 0)
            rt_panic("a.tre", 1, 40, "division by zero");
        if (t0 == INT64_MIN && t1 == -1)
            rt_panic("a.tre", 1, 40, "integer overflow");
        t2 = t0 """ + op + """ t1;
      """)

  test("shifts check the count"):
    assertOperator("<<", """
      if (t1 < 0 || t1 > 63)
          rt_panic("a.tre", 1, 40, "shift out of range");
      t2 = (int64_t)((uint64_t)t0 << t1);
    """)
    assertOperator(">>", """
      if (t1 < 0 || t1 > 63)
          rt_panic("a.tre", 1, 40, "shift out of range");
      t2 = t0 >> t1;
    """)

  test("bit operators need no checks"):
    assertOperator("&", "t2 = t0 & t1;")
    assertOperator("^", "t2 = t0 ^ t1;")
    assertOperator("|", "t2 = t0 | t1;")

  test("variables are copied"):
    assertGenerates("fn main() -> int { var x = 1; x = 2; x }", """
      #include "tre_runtime.h"
      int64_t tre_main(void);
      int64_t tre_main(void) {
          int64_t t0;
          int64_t t1;
          int64_t t2;
          int64_t t3;
          t1 = 1;
          t0 = t1;
          t2 = 2;
          t0 = t2;
          t3 = t0;
          return t3;
      }
    """)

  test("a unit is one byte"):
    assertGenerates("fn f(a: unit) { }\nfn main() -> int { f(()); 0 }", """
      #include "tre_runtime.h"
      uint8_t tre_f(uint8_t t0);
      int64_t tre_main(void);
      uint8_t tre_f(uint8_t t0) {
          uint8_t t1;
          t1 = 0;
          return t1;
      }
      int64_t tre_main(void) {
          uint8_t t0;
          uint8_t t1;
          int64_t t2;
          t0 = 0;
          t1 = tre_f(t0);
          t2 = 0;
          return t2;
      }
    """)

  test("print_int calls the runtime"):
    val c = generated("fn main() -> int { print_int(7); 0 }")
    assert(linesOf(c).containsSlice(List("t0 = 7;", "rt_print_int(t0);", "t1 = 0;")), c)

  test("bools are one byte, 0 or 1"):
    assertGenerates("fn f(a: bool) -> bool { !a }\nfn main() -> int { let _ = f(true); 0 }", """
      #include "tre_runtime.h"
      uint8_t tre_f(uint8_t t0);
      int64_t tre_main(void);
      uint8_t tre_f(uint8_t t0) {
          uint8_t t1;
          t1 = !t0;
          return t1;
      }
      int64_t tre_main(void) {
          uint8_t t0;
          uint8_t t1;
          int64_t t2;
          t0 = 1;
          t1 = tre_f(t0);
          t2 = 0;
          return t2;
      }
    """)

  test("comparisons need no checks"):
    for op <- List("==", "!=", "<", "<=", ">", ">=") do
      val c = generated("fn f(a: int, b: int) -> bool { a " + op + " b }\nfn main() -> int { 0 }")
      assert(linesOf(c).containsSlice(List("uint8_t t2;", "t2 = t0 " + op + " t1;", "return t2;")), c)

  // The first block has no label, because nothing jumps to it.
  test("an if becomes labels and gotos"):
    val c = generated("fn f(c: bool) -> int { if c { 1 } else { 2 } }\nfn main() -> int { 0 }")
    val body = linesOf(c).dropWhile(_ != "int64_t t3;").drop(1).takeWhile(_ != "}")
    assertEquals(body, linesOf("""
          if (t0)
              goto b1;
          goto b2;
      b1:
          t2 = 1;
          t1 = t2;
          goto b3;
      b2:
          t3 = 2;
          t1 = t3;
          goto b3;
      b3:
          return t1;
    """))

  test("labels are at the start of the line"):
    val c = generated("fn main() -> int { if true { 1 } else { 2 } }")
    assert(c.contains("\nb1:\n    "), c)

  test("panic and exit call the runtime with their position"):
    val c = generated("fn main() -> int {\nif true { panic(\"no\") }\nexit(3)\n}")
    assert(linesOf(c).containsSlice(List("rt_panic(\"a.tre\", 2, 11, \"no\");", "__builtin_unreachable();")), c)
    assert(linesOf(c).containsSlice(List("rt_exit(\"a.tre\", 3, 1, t4);", "__builtin_unreachable();")), c)

  test("the message of a panic is escaped like a path"):
    val c = generated("fn main() -> int { panic(\"a\\n\\\"??/\\\\\u00c3\") }")
    assert(c.contains("\"a\\012\\042\\077\\077/\\134\\303\""), c)

  test("a never function is declared with one byte"):
    val c = generated("fn f() -> never { while true { } }\nfn main() -> int { f() }")
    assert(linesOf(c).contains("uint8_t tre_f(void);"), c)
    assert(linesOf(c).containsSlice(List("t0 = tre_f();", "__builtin_unreachable();")), c)

  test("a loop jumps back to its condition"):
    val c = generated("fn f(c: bool) { while c { } }\nfn main() -> int { 0 }")
    val body = linesOf(c).dropWhile(_ != "goto b1;").takeWhile(_ != "}")
    assertEquals(body, linesOf("""
          goto b1;
      b1:
          if (t0)
              goto b2;
          goto b3;
      b2:
          t1 = 0;
          goto b1;
      b3:
          t2 = 0;
          return t2;
    """))

  test("a panic names the file its position belongs to"):
    val source = "fn main() -> int { return 1 + 2 }"
    val program = lower.lower(checker.check(parser.parse(lexer.lex(source, 1)), 1))
    val c = cgen.generate(program, ArrayBuffer("first.tre", "second.tre"))
    assert(c.contains("rt_panic(\"second.tre\", 1, 29, "), c)
    assert(!c.contains("first.tre"), c)

  test("printable characters in a path stay as they are"):
    assertEquals(panicPath("my dir/~100%'s.tre"), "\"my dir/~100%'s.tre\"")

  test("quotes and backslashes in a path are escaped"):
    assertEquals(panicPath("a\"b\\n.tre"), "\"a\\042b\\134n.tre\"")

  // ??/ means a backslash in C11.
  test("question marks in a path are escaped"):
    assertEquals(panicPath("a??/b.tre"), "\"a\\077\\077/b.tre\"")

  // Three digits, so a digit after the escape is not taken as part of it.
  test("control characters in a path are escaped with three digits"):
    assertEquals(panicPath("a\n1\t2\u007f.tre"), "\"a\\0121\\0112\\177.tre\"")

  // Main passes the path with one character per byte. These two are the UTF-8 for an e with an accent.
  test("bytes outside ASCII in a path are escaped"):
    assertEquals(panicPath("caf\u00c3\u00a91.tre"), "\"caf\\303\\2511.tre\"")
