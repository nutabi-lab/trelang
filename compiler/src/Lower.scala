package lower

import scala.collection.mutable.ArrayBuffer

// Turns the typed tree into the intermediate representation.
// Functions keep their order, so the indexes in calls stay valid.
def lower(program: typed.TypedProgram): ir.Program =
  val functions = ArrayBuffer[ir.Function]()
  for function <- program.functions do functions.append(Lowerer(function).lowerFunction())
  ir.Program(functions)

// Lowers one function, so temporaries are numbered from 0 in each.
private class Lowerer(function: typed.TypedFunction):
  val instructions = ArrayBuffer[ir.Instruction]()
  // Indexed by temporary.
  val tempTypes = ArrayBuffer[Int]()

  def lowerFunction(): ir.Function =
    // The parameters come first, so local i is temporary i.
    for paramType <- function.paramTypes do newTemp(paramType)
    // The checker made sure there is a return. Statements after it never run.
    val result = function.body(0).kind match
      case typed.TypedStmtKind.Return(value) => lowerExpr(value)
    val block = ir.Block(instructions, ir.Terminator.Return(result))
    ir.Function(
      function.name,
      function.paramTypes.length,
      tempTypes,
      function.returnType,
      ArrayBuffer(block)
    )

  // Returns the temporary that holds the value.
  // Operands and arguments are lowered left to right, which fixes the order they run in.
  def lowerExpr(expr: typed.TypedExpr): Int = expr.kind match
    case typed.TypedExprKind.IntLiteral(value) =>
      val target = newTemp(expr.typeId)
      emit(expr.pos, ir.InstructionKind.IntConst(target, value))
      target
    // Parameters never change, so there is no need for a copy.
    case typed.TypedExprKind.Local(index) => index
    case typed.TypedExprKind.Binary(op, left, right) =>
      val loweredLeft = lowerExpr(left)
      val loweredRight = lowerExpr(right)
      val target = newTemp(expr.typeId)
      emit(expr.pos, ir.InstructionKind.Binary(target, op, loweredLeft, loweredRight))
      target
    case typed.TypedExprKind.Call(callee, arguments) =>
      val temps = ArrayBuffer[Int]()
      for argument <- arguments do temps.append(lowerExpr(argument))
      val target = newTemp(expr.typeId)
      emit(expr.pos, ir.InstructionKind.Call(target, callee, temps))
      target

  // Makes a temporary and returns its number.
  def newTemp(typeId: Int): Int =
    val temp = tempTypes.length
    tempTypes.append(typeId)
    temp

  def emit(pos: errors.Pos, kind: ir.InstructionKind): Unit =
    instructions.append(ir.Instruction(pos, kind))
