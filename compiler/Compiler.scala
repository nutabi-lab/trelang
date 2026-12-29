// Turns tre source into C. The stages go here, one after another:
// lexer, parser, checker, IR, C output.
def compile(source: String, file: Int): String =
  fail(Pos(file, 1, 1), "the compiler is not written yet")
