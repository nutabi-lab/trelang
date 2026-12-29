package errors

// A place in the source. Lines and columns start at 1; a column counts bytes.
case class Pos(file: Int, line: Int, column: Int)

class CompileError(val pos: Pos, message: String) extends Exception(message)

// Reports an error in the user's program and stops compiling.
// Only Main and the unit tests may catch CompileError.
def fail(pos: Pos, message: String): Nothing =
  throw CompileError(pos, message)
