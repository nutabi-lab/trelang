package ir

import scala.collection.mutable.ArrayBuffer

// The intermediate representation: what lowering builds and the C output reads.
// Expressions are flattened into instructions that work on numbered temporaries.

// target, source, operand, left, right and arguments are temporaries, and so is the value of a PrintInt.
enum InstructionKind:
  // Also makes a unit, always from 0, and a bool, from 0 or 1.
  case IntConst(target: Int, value: Long)
  case Copy(target: Int, source: Int)
  case Not(target: Int, operand: Int)
  case Binary(target: Int, op: ops.BinaryOp, left: Int, right: Int)
  // function is an index into Program.functions.
  case Call(target: Int, function: Int, arguments: ArrayBuffer[Int])
  case PrintInt(value: Int)
  // Neither goes on to the next instruction. code is a temporary.
  case Panic(message: String)
  case Exit(code: Int)

// pos is where a panic is reported.
case class Instruction(pos: errors.Pos, kind: InstructionKind)

// How a block ends. Labels are those of blocks in the same function.
enum Terminator:
  case Return(value: Int)
  case Jump(label: Int)
  // condition is a temporary.
  case Branch(condition: Int, thenLabel: Int, elseLabel: Int)
  // After a Panic, an Exit or a call to a function that returns never.
  case Unreachable

// Labels are unique in a function, but may have gaps.
case class Block(label: Int, instructions: ArrayBuffer[Instruction], terminator: Terminator)

// Temporaries 0 to paramCount-1 are the parameters. The other locals follow them. The first block is the entry,
// and nothing jumps to it.
case class Function(
  name: String,
  paramCount: Int,
  tempTypes: ArrayBuffer[Int],
  returnType: Int,
  blocks: ArrayBuffer[Block]
)

// In the same order as TypedProgram.functions.
case class Program(functions: ArrayBuffer[Function])
