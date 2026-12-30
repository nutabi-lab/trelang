package cgen

import scala.collection.mutable.ArrayBuffer

// Turns the intermediate representation into C.
// files holds the path of each source file, indexed by Pos.file, with one character per byte.
def generate(program: ir.Program, files: ArrayBuffer[String]): String =
  CGenerator(program, files).run()

// Each method emits its piece of C: it appends it to out.
private class CGenerator(program: ir.Program, files: ArrayBuffer[String]):
  val out = StringBuilder()

  // C needs a function declared before it is called, so all declarations come first.
  def run(): String =
    emit("#include \"tre_runtime.h\"\n\n")
    for function <- program.functions do
      declaration(function)
      emit(";\n")
    for function <- program.functions do
      emit("\n")
      definition(function)
    out.toString

  // Functions

  // Without the ; or the body that follows it.
  def declaration(function: ir.Function): Unit =
    cType(function.returnType)
    emit(" ")
    functionName(function)
    emit("(")
    // In C, () would leave the parameters unspecified.
    if function.paramCount == 0 then emit("void")
    else parameters(function)
    emit(")")

  def parameters(function: ir.Function): Unit =
    for index <- 0 until function.paramCount do
      if index > 0 then emit(", ")
      typedTemp(function, index)

  def definition(function: ir.Function): Unit =
    declaration(function)
    emit(" {\n")
    temporaries(function)
    for i <- 0 until function.blocks.length do
      // Nothing jumps to the first block.
      if i > 0 then labelLine(function.blocks(i).label)
      blockBody(function.blocks(i))
    emit("}\n")

  // The parameters are already declared. An empty line separates the rest from the statements.
  def temporaries(function: ir.Function): Unit =
    for index <- function.paramCount until function.tempTypes.length do
      emit("    ")
      typedTemp(function, index)
      emit(";\n")
    if function.tempTypes.length > function.paramCount then emit("\n")

  // Statements

  def labelLine(label: Int): Unit =
    labelName(label)
    emit(":\n")

  def blockBody(block: ir.Block): Unit =
    for instruction <- block.instructions do
      emit("    ")
      statement(instruction)
      emit("\n")
    emit("    ")
    terminator(block.terminator)
    emit("\n")

  def statement(instruction: ir.Instruction): Unit = instruction.kind match
    case ir.InstructionKind.IntConst(target, value) => intConst(target, value)
    case ir.InstructionKind.Copy(target, source) => copy(target, source)
    case ir.InstructionKind.Not(target, operand) => not(target, operand)
    case ir.InstructionKind.Binary(target, op, left, right) =>
      binary(instruction.pos, target, op, left, right)
    case ir.InstructionKind.Call(target, callee, arguments) => call(target, callee, arguments)
    case ir.InstructionKind.PrintInt(value) => printInt(value)
    case ir.InstructionKind.Panic(message) => panic(instruction.pos, message)
    case ir.InstructionKind.Exit(code) => exit(instruction.pos, code)

  // C has no literal for the smallest int.
  def intConst(target: Int, value: Long): Unit =
    assign(target)
    if value == Long.MinValue then emit("INT64_MIN")
    else emitInt(value)
    emit(";")

  def copy(target: Int, source: Int): Unit =
    assign(target)
    temp(source)
    emit(";")

  def not(target: Int, operand: Int): Unit =
    assign(target)
    emit("!")
    temp(operand)
    emit(";")

  def call(target: Int, callee: Int, arguments: ArrayBuffer[Int]): Unit =
    assign(target)
    functionName(program.functions(callee))
    emit("(")
    temps(arguments)
    emit(");")

  def printInt(value: Int): Unit =
    emit("rt_print_int(")
    temp(value)
    emit(");")

  def terminator(terminator: ir.Terminator): Unit = terminator match
    case ir.Terminator.Return(value) =>
      emit("return ")
      temp(value)
      emit(";")
    case ir.Terminator.Jump(label) => goTo(label)
    case ir.Terminator.Branch(condition, thenLabel, elseLabel) =>
      branch(condition, thenLabel, elseLabel)
    case ir.Terminator.Unreachable => emit("__builtin_unreachable();")

  def branch(condition: Int, thenLabel: Int, elseLabel: Int): Unit =
    emit("if (")
    temp(condition)
    emit(")\n        ")
    goTo(thenLabel)
    nextStatement()
    goTo(elseLabel)

  def goTo(label: Int): Unit =
    emit("goto ")
    labelName(label)
    emit(";")

  // Operators

  def binary(pos: errors.Pos, target: Int, op: ops.BinaryOp, left: Int, right: Int): Unit = op match
    case ops.BinaryOp.Add => overflowChecked(pos, "add", target, left, right)
    case ops.BinaryOp.Sub => overflowChecked(pos, "sub", target, left, right)
    case ops.BinaryOp.Mul => overflowChecked(pos, "mul", target, left, right)
    case ops.BinaryOp.Div | ops.BinaryOp.Rem =>
      checkDivisor(pos, right)
      checkQuotient(pos, left, right)
      plainBinary(target, op, left, right)
    case ops.BinaryOp.ShiftLeft =>
      checkShiftCount(pos, right)
      shiftLeft(target, left, right)
    case ops.BinaryOp.ShiftRight =>
      checkShiftCount(pos, right)
      plainBinary(target, op, left, right)
    case ops.BinaryOp.BitAnd | ops.BinaryOp.BitXor | ops.BinaryOp.BitOr =>
      plainBinary(target, op, left, right)
    case ops.BinaryOp.Equal | ops.BinaryOp.NotEqual => plainBinary(target, op, left, right)
    case ops.BinaryOp.Less | ops.BinaryOp.LessEqual => plainBinary(target, op, left, right)
    case ops.BinaryOp.Greater | ops.BinaryOp.GreaterEqual => plainBinary(target, op, left, right)

  // The builtin stores the result in target and returns whether it overflowed.
  // name is the operation in the builtin's name: add, sub or mul.
  def overflowChecked(pos: errors.Pos, name: String, target: Int, left: Int, right: Int): Unit =
    emit("if (__builtin_")
    emit(name)
    emit("_overflow(")
    temp(left)
    emit(", ")
    temp(right)
    emit(", &")
    temp(target)
    emit("))")
    panicBranch(pos, "integer overflow")

  def plainBinary(target: Int, op: ops.BinaryOp, left: Int, right: Int): Unit =
    assign(target)
    temp(left)
    emit(" ")
    emit(ops.symbol(op))
    emit(" ")
    temp(right)
    emit(";")

  // Shifting a negative number left is undefined in C, so the shift is done unsigned.
  def shiftLeft(target: Int, left: Int, right: Int): Unit =
    assign(target)
    emit("(int64_t)((uint64_t)")
    temp(left)
    emit(" << ")
    temp(right)
    emit(");")

  // Checks: each is an if that panics, then the start of the line for the next statement.

  def checkDivisor(pos: errors.Pos, right: Int): Unit =
    emit("if (")
    temp(right)
    emit(" == 0)")
    panicBranch(pos, "division by zero")
    nextStatement()

  // Only the smallest int divided by -1 does not fit.
  def checkQuotient(pos: errors.Pos, left: Int, right: Int): Unit =
    emit("if (")
    temp(left)
    emit(" == INT64_MIN && ")
    temp(right)
    emit(" == -1)")
    panicBranch(pos, "integer overflow")
    nextStatement()

  def checkShiftCount(pos: errors.Pos, right: Int): Unit =
    emit("if (")
    temp(right)
    emit(" < 0 || ")
    temp(right)
    emit(" > 63)")
    panicBranch(pos, "shift out of range")
    nextStatement()

  def nextStatement(): Unit =
    emit("\n    ")

  // Ending the program

  // The body of an if, on its own line.
  def panicBranch(pos: errors.Pos, message: String): Unit =
    emit("\n        ")
    panic(pos, message)

  def panic(pos: errors.Pos, message: String): Unit =
    emit("rt_panic(")
    sourcePosition(pos)
    emit(", ")
    cString(message)
    emit(");")

  def exit(pos: errors.Pos, code: Int): Unit =
    emit("rt_exit(")
    sourcePosition(pos)
    emit(", ")
    temp(code)
    emit(");")

  // The file, line and column arguments.
  def sourcePosition(pos: errors.Pos): Unit =
    cString(files(pos.file))
    emit(", ")
    emitInt(pos.line)
    emit(", ")
    emitInt(pos.column)

  // Names and types

  def assign(target: Int): Unit =
    temp(target)
    emit(" = ")

  def typedTemp(function: ir.Function, index: Int): Unit =
    cType(function.tempTypes(index))
    emit(" ")
    temp(index)

  def temps(indexes: ArrayBuffer[Int]): Unit =
    for i <- 0 until indexes.length do
      if i > 0 then emit(", ")
      temp(indexes(i))

  def labelName(label: Int): Unit =
    emit("b")
    emitInt(label)

  def temp(index: Int): Unit =
    emit("t")
    emitInt(index)

  // The prefix keeps the program's names apart from C's.
  def functionName(function: ir.Function): Unit =
    emit("tre_")
    emit(function.name)

  // An unknown type is a mistake in the compiler, not in the user's program.
  // bool is 0 or 1. unit and never have no value to speak of. One byte holds any of them.
  def cType(typeId: Int): Unit =
    if typeId == typed.intType then emit("int64_t")
    else if typeId == typed.boolType || typeId == typed.unitType || typeId == typed.neverType then
      emit("uint8_t")
    else errors.fail(errors.emptyPos(0, 1, 1), "internal error: type without a C type")

  // Strings

  // Every character of text is one byte.
  def cString(text: String): Unit =
    emit("\"")
    for char <- text do cChar(char)
    emit("\"")

  // Escapes with three octal digits, the most C reads, so a digit after them stays separate.
  // ? is escaped because C11 turns ??/ into a backslash.
  def cChar(char: Char): Unit =
    if char == '"' || char == '\\' || char == '?' || char < ' ' || char > '~' then
      emit("\\")
      emitInt(char / 64)
      emitInt(char / 8 % 8)
      emitInt(char % 8)
    else out.append(char)

  // Output

  def emit(text: String): Unit = out.append(text)

  def emitInt(value: Long): Unit = out.append(value)
