package cgen

import scala.collection.mutable.ArrayBuffer

// Each method appends its piece of C to out.
private class CGenerator(program: ir.Program, files: ArrayBuffer[String]):
  val out = StringBuilder()

  // C needs a function declared before it is called, so all declarations come first.
  def run(): String =
    out.append("#include \"tre_runtime.h\"\n\n")
    for function <- program.functions do
      declaration(function)
      out.append(";\n")
    for function <- program.functions do
      out.append('\n')
      definition(function)
    out.toString

  // Functions

  // Without the ; or the body that follows it.
  def declaration(function: ir.Function): Unit =
    cType(function.returnType)
    out.append(' ')
    functionName(function)
    out.append('(')
    // In C, () would leave the parameters unspecified.
    if function.paramCount == 0 then out.append("void")
    else parameters(function)
    out.append(')')

  def parameters(function: ir.Function): Unit =
    for index <- 0 until function.paramCount do
      if index > 0 then out.append(", ")
      typedTemp(function, index)

  def definition(function: ir.Function): Unit =
    declaration(function)
    out.append(" {\n")
    temporaries(function)
    for block <- function.blocks do blockBody(block)
    out.append("}\n")

  // The parameters are already declared. An empty line separates the rest from the statements.
  def temporaries(function: ir.Function): Unit =
    for index <- function.paramCount until function.tempTypes.length do
      out.append("    ")
      typedTemp(function, index)
      out.append(";\n")
    if function.tempTypes.length > function.paramCount then out.append('\n')

  // Statements

  def blockBody(block: ir.Block): Unit =
    for instruction <- block.instructions do
      out.append("    ")
      statement(instruction)
      out.append('\n')
    out.append("    ")
    terminator(block.terminator)
    out.append('\n')

  def statement(instruction: ir.Instruction): Unit = instruction.kind match
    case ir.InstructionKind.IntConst(target, value) =>
      assign(target)
      if value == Long.MinValue then out.append("INT64_MIN")
      else out.append(value)
      out.append(';')
    case ir.InstructionKind.Binary(target, op, left, right) =>
      // TODO: the other operators.
      if op != ops.BinaryOp.Add then errors.fail(instruction.pos, "not supported yet")
      checkedAdd(instruction.pos, target, left, right)
    case ir.InstructionKind.Call(target, callee, arguments) =>
      assign(target)
      functionName(program.functions(callee))
      out.append('(')
      temps(arguments)
      out.append(");")

  // The builtin stores the sum in target and returns whether it overflowed.
  def checkedAdd(pos: errors.Pos, target: Int, left: Int, right: Int): Unit =
    out.append("if (__builtin_add_overflow(")
    temp(left)
    out.append(", ")
    temp(right)
    out.append(", &")
    temp(target)
    out.append("))\n        ")
    panic(pos, "integer overflow")

  def terminator(terminator: ir.Terminator): Unit = terminator match
    case ir.Terminator.Return(value) =>
      out.append("return ")
      temp(value)
      out.append(';')

  // message must not need escaping.
  def panic(pos: errors.Pos, message: String): Unit =
    out.append("rt_panic(")
    cString(files(pos.file))
    out.append(", ")
    out.append(pos.line)
    out.append(", ")
    out.append(pos.column)
    out.append(", \"")
    out.append(message)
    out.append("\");")

  // Names and types

  def assign(target: Int): Unit =
    temp(target)
    out.append(" = ")

  def typedTemp(function: ir.Function, index: Int): Unit =
    cType(function.tempTypes(index))
    out.append(' ')
    temp(index)

  def temps(indexes: ArrayBuffer[Int]): Unit =
    for i <- 0 until indexes.length do
      if i > 0 then out.append(", ")
      temp(indexes(i))

  def temp(index: Int): Unit =
    out.append('t')
    out.append(index)

  // The prefix keeps the program's names apart from C's.
  def functionName(function: ir.Function): Unit =
    out.append("tre_")
    out.append(function.name)

  // An unknown type is a mistake in the compiler, not in the user's program.
  def cType(typeId: Int): Unit =
    if typeId == typed.intType then out.append("int64_t")
    else errors.fail(errors.Pos(0, 1, 1), "internal error: type without a C type")

  // Strings

  // Every character of text is one byte.
  def cString(text: String): Unit =
    out.append('"')
    for char <- text do cChar(char)
    out.append('"')

  // Escapes with three octal digits, the most C reads, so a digit after them stays separate.
  // ? is escaped because C11 turns ??/ into a backslash.
  def cChar(char: Char): Unit =
    if char == '"' || char == '\\' || char == '?' || char < ' ' || char > '~' then
      out.append('\\')
      out.append(char / 64)
      out.append(char / 8 % 8)
      out.append(char % 8)
    else out.append(char)

// Turns the intermediate representation into C.
// files holds the path of each source file, indexed by Pos.file, with one character per byte.
def generate(program: ir.Program, files: ArrayBuffer[String]): String =
  CGenerator(program, files).run()
