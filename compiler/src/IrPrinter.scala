package irprinter

import scala.collection.mutable.ArrayBuffer

// Prints the intermediate representation, without positions.
// Temporaries print as t0, t1, ... and blocks as b0, b1, ...

def printProgram(out: StringBuilder, program: ir.Program): Unit =
  var i = 0
  while i < program.functions.length do
    printFunction(out, program, program.functions(i))
    i += 1

private def printFunction(out: StringBuilder, program: ir.Program, function: ir.Function): Unit =
  out.append("fn ")
  out.append(function.name)
  out.append("(")
  printParameters(out, function)
  out.append(") -> ")
  out.append(typed.typeName(function.returnType))
  out.append("\n")
  var i = 0
  while i < function.blocks.length do
    printLabel(out, function.blocks(i).label)
    out.append(":\n")
    printBlock(out, program, function, function.blocks(i))
    i += 1

private def printParameters(out: StringBuilder, function: ir.Function): Unit =
  var i = 0
  while i < function.paramCount do
    if i > 0 then out.append(", ")
    printTypedTemp(out, function, i)
    i += 1

private def printBlock(
  out: StringBuilder,
  program: ir.Program,
  function: ir.Function,
  block: ir.Block
): Unit =
  var i = 0
  while i < block.instructions.length do
    out.append("  ")
    printInstruction(out, program, function, block.instructions(i))
    out.append("\n")
    i += 1
  out.append("  ")
  printTerminator(out, block.terminator)
  out.append("\n")

private def printInstruction(
  out: StringBuilder,
  program: ir.Program,
  function: ir.Function,
  instruction: ir.Instruction
): Unit =
  instruction.kind match
    case ir.InstructionKind.IntConst(target, value) =>
      printTarget(out, function, target)
      printConst(out, function.tempTypes(target), value)
    case ir.InstructionKind.Copy(target, source) =>
      printTarget(out, function, target)
      printTemp(out, source)
    case ir.InstructionKind.Not(target, operand) =>
      printTarget(out, function, target)
      out.append("!")
      printTemp(out, operand)
    case ir.InstructionKind.Binary(target, op, left, right) =>
      printTarget(out, function, target)
      printTemp(out, left)
      out.append(" ")
      out.append(ops.symbol(op))
      out.append(" ")
      printTemp(out, right)
    case ir.InstructionKind.Call(target, callee, arguments) =>
      printTarget(out, function, target)
      out.append(program.functions(callee).name)
      out.append("(")
      printTemps(out, arguments)
      out.append(")")
    case ir.InstructionKind.PrintInt(value) =>
      out.append("print_int(")
      printTemp(out, value)
      out.append(")")
    case ir.InstructionKind.Panic(message) =>
      out.append("panic(")
      treeprinter.printString(out, message)
      out.append(")")
    case ir.InstructionKind.Exit(code) =>
      out.append("exit(")
      printTemp(out, code)
      out.append(")")

private def printTerminator(out: StringBuilder, terminator: ir.Terminator): Unit =
  terminator match
    case ir.Terminator.Return(value) =>
      out.append("return ")
      printTemp(out, value)
    case ir.Terminator.Jump(label) =>
      out.append("jump ")
      printLabel(out, label)
    case ir.Terminator.Branch(condition, thenLabel, elseLabel) =>
      out.append("branch ")
      printTemp(out, condition)
      out.append(", ")
      printLabel(out, thenLabel)
      out.append(", ")
      printLabel(out, elseLabel)
    case ir.Terminator.Unreachable => out.append("unreachable")

private def printTarget(out: StringBuilder, function: ir.Function, target: Int): Unit =
  printTypedTemp(out, function, target)
  out.append(" = ")

private def printConst(out: StringBuilder, typeId: Int, value: Long): Unit =
  if typeId == typed.unitType then out.append("()")
  else if typeId == typed.boolType then out.append(if value == 0 then "false" else "true")
  else out.append(value)

private def printTypedTemp(out: StringBuilder, function: ir.Function, temp: Int): Unit =
  printTemp(out, temp)
  out.append(": ")
  out.append(typed.typeName(function.tempTypes(temp)))

private def printTemps(out: StringBuilder, temps: ArrayBuffer[Int]): Unit =
  var i = 0
  while i < temps.length do
    if i > 0 then out.append(", ")
    printTemp(out, temps(i))
    i += 1

private def printLabel(out: StringBuilder, label: Int): Unit =
  out.append("b")
  out.append(label)

private def printTemp(out: StringBuilder, temp: Int): Unit =
  out.append("t")
  out.append(temp)
