package cgen

import scala.collection.mutable.ArrayBuffer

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
    for block <- function.blocks do blockBody(block)
    emit("}\n")

  // The parameters are already declared. An empty line separates the rest from the statements.
  def temporaries(function: ir.Function): Unit =
    for index <- function.paramCount until function.tempTypes.length do
      emit("    ")
      typedTemp(function, index)
      emit(";\n")
    if function.tempTypes.length > function.paramCount then emit("\n")

  // Statements

  def blockBody(block: ir.Block): Unit =
    for instruction <- block.instructions do
      emit("    ")
      statement(instruction)
      emit("\n")
    emit("    ")
    terminator(block.terminator)
    emit("\n")

  def statement(instruction: ir.Instruction): Unit = instruction.kind match
    case ir.InstructionKind.IntConst(target, value) =>
      assign(target)
      if value == Long.MinValue then emit("INT64_MIN")
      else emitInt(value)
      emit(";")
    case ir.InstructionKind.Binary(target, op, left, right) => op match
      case ops.BinaryOp.Add | ops.BinaryOp.Sub | ops.BinaryOp.Mul =>
        checkedBuiltin(instruction.pos, target, op, left, right)
      case ops.BinaryOp.Div | ops.BinaryOp.Rem =>
        checkedDivRem(instruction.pos, target, op, left, right)
      case ops.BinaryOp.ShiftLeft =>
        checkedShiftLeft(instruction.pos, target, left, right)
      case ops.BinaryOp.ShiftRight =>
        checkedShiftRight(instruction.pos, target, left, right)
      case ops.BinaryOp.BitAnd | ops.BinaryOp.BitOr | ops.BinaryOp.BitXor =>
        bitwise(target, op, left, right)
    case ir.InstructionKind.Call(target, callee, arguments) =>
      assign(target)
      functionName(program.functions(callee))
      emit("(")
      temps(arguments)
      emit(");")

  // The builtin stores the result in target and returns whether it overflowed.
  def checkedBuiltin(pos: errors.Pos, target: Int, op: ops.BinaryOp, left: Int, right: Int): Unit =
    val builtin = op match
      case ops.BinaryOp.Add => "if (__builtin_add_overflow("
      case ops.BinaryOp.Sub => "if (__builtin_sub_overflow("
      case ops.BinaryOp.Mul => "if (__builtin_mul_overflow("
      case _ => errors.fail(pos, "internal error: operator without a builtin")
    emit(builtin)
    temp(left)
    emit(", ")
    temp(right)
    emit(", &")
    temp(target)
    emit("))\n        ")
    panic(pos, "integer overflow")

  def checkedDivRem(pos: errors.Pos, target: Int, op: ops.BinaryOp, left: Int, right: Int): Unit =
    preDivRemCheck(pos, left, right)
    uncheckedSimpleBinary(target, op, left, right)

  def checkedShiftLeft(pos: errors.Pos, target: Int, left: Int, right: Int): Unit =
    preShiftCheck(pos, right)
    temp(target)
    emit(" = (int64_t)((uint64_t)")
    temp(left)
    emit(" << ")
    temp(right)
    emit(");")

  def checkedShiftRight(pos: errors.Pos, target: Int, left: Int, right: Int): Unit =
    preShiftCheck(pos, right)
    uncheckedSimpleBinary(target, ops.BinaryOp.ShiftRight, left, right)

  def bitwise(target: Int, op: ops.BinaryOp, left: Int, right: Int): Unit =
    uncheckedSimpleBinary(target, op, left, right)

  def uncheckedSimpleBinary(target: Int, op: ops.BinaryOp, left: Int, right: Int): Unit =
    temp(target)
    emit(" = ")
    temp(left)
    emit(" ")
    emit(ops.symbol(op))
    emit(" ")
    temp(right)
    emit(";")

  def preDivRemCheck(pos: errors.Pos, left: Int, right: Int): Unit =
    emit("if (")
    temp(right)
    emit(" == 0)\n        ")
    panic(pos, "division by zero")
    emit("\n    if (")
    temp(left)
    emit(" == INT64_MIN && ")
    temp(right)
    emit(" == -1)\n        ")
    panic(pos, "integer overflow")
    emit("\n    ")

  def preShiftCheck(pos: errors.Pos, right: Int): Unit =
    emit("if (")
    temp(right)
    emit(" < 0 || ")
    temp(right)
    emit(" > 63)\n        ")
    panic(pos, "shift out of range")
    emit("\n    ")

  def terminator(terminator: ir.Terminator): Unit = terminator match
    case ir.Terminator.Return(value) =>
      emit("return ")
      temp(value)
      emit(";")

  // message must not need escaping.
  def panic(pos: errors.Pos, message: String): Unit =
    emit("rt_panic(")
    cString(files(pos.file))
    emit(", ")
    emitInt(pos.line)
    emit(", ")
    emitInt(pos.column)
    emit(", \"")
    emit(message)
    emit("\");")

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

  def temp(index: Int): Unit =
    emit("t")
    emitInt(index)

  // The prefix keeps the program's names apart from C's.
  def functionName(function: ir.Function): Unit =
    emit("tre_")
    emit(function.name)

  // An unknown type is a mistake in the compiler, not in the user's program.
  def cType(typeId: Int): Unit =
    if typeId == typed.intType then emit("int64_t")
    else errors.fail(errors.Pos(0, 1, 1), "internal error: type without a C type")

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

// Turns the intermediate representation into C.
// files holds the path of each source file, indexed by Pos.file, with one character per byte.
def generate(program: ir.Program, files: ArrayBuffer[String]): String =
  CGenerator(program, files).run()
