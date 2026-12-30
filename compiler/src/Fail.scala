package errors

// A range in the source, up to but without the character at endLine and endColumn.
// Lines and columns start at 1; a column counts bytes.
case class Pos(file: Int, line: Int, column: Int, endLine: Int, endColumn: Int)

class CompileError(val pos: Pos, message: String) extends Exception(message)

// From the start of first to the end of last.
def join(first: Pos, last: Pos): Pos =
  Pos(first.file, first.line, first.column, last.endLine, last.endColumn)

// A range with nothing in it.
def emptyPos(file: Int, line: Int, column: Int): Pos =
  Pos(file, line, column, line, column)

// Reports an error in the user's program and stops compiling.
// Only Main and the unit tests may catch CompileError.
def fail(pos: Pos, message: String): Nothing =
  throw CompileError(pos, message)
