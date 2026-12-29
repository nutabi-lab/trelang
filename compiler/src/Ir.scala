package ir

import scala.collection.mutable.ArrayBuffer

// The intermediate representation: what lowering builds and the C output reads.
// Expressions are flattened into instructions that work on numbered temporaries.

// target, source, left, right and arguments are temporaries, and so is the value of a PrintInt.
enum InstructionKind:
  // Also makes a unit, always from 0.
  case IntConst(target: Int, value: Long)
  case Copy(target: Int, source: Int)
  case Binary(target: Int, op: ops.BinaryOp, left: Int, right: Int)
  // function is an index into Program.functions.
  case Call(target: Int, function: Int, arguments: ArrayBuffer[Int])
  case PrintInt(value: Int)

// pos is where a panic is reported.
case class Instruction(pos: errors.Pos, kind: InstructionKind)

// How a block ends.
enum Terminator:
  case Return(value: Int)

case class Block(instructions: ArrayBuffer[Instruction], terminator: Terminator)

// Temporaries 0 to paramCount-1 are the parameters. The other locals follow them. Block 0 is the entry.
case class Function(
  name: String,
  paramCount: Int,
  tempTypes: ArrayBuffer[Int],
  returnType: Int,
  blocks: ArrayBuffer[Block]
)

// In the same order as TypedProgram.functions.
case class Program(functions: ArrayBuffer[Function])
