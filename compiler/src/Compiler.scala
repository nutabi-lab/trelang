package compiler

// Turns tre source into C. The stages go here, one after another:
// lexer, parser, checker, IR, C output.
def compile(source: String, file: Int): String =
  errors.fail(errors.Pos(file, 1, 1), "the compiler is not written yet")
