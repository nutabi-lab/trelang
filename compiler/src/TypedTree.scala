package typed

import scala.collection.mutable.ArrayBuffer

// The typed tree: what the checker builds and the next stage reads.
// Names are resolved to indexes, and every expression has a type.
// Nothing is optional: where the source leaves out a value, there is a Unit.

// Types are ids.
val intType = 0
val unitType = 1
val neverType = 2
val boolType = 3

case class TypedExpr(pos: errors.Pos, typeId: Int, kind: TypedExprKind)

enum TypedExprKind:
  case IntLiteral(value: Long)
  case BoolLiteral(value: Boolean)
  // The value ().
  case Unit
  // An index into TypedFunction.locals.
  case Local(index: Int)
  case Not(operand: TypedExpr)
  // opPos is the operator, where a panic is reported.
  case Binary(op: ops.BinaryOp, opPos: errors.Pos, left: TypedExpr, right: TypedExpr)
  case And(left: TypedExpr, right: TypedExpr)
  case Or(left: TypedExpr, right: TypedExpr)
  // function is an index into TypedProgram.functions.
  case Call(function: Int, arguments: ArrayBuffer[TypedExpr])
  case PrintInt(value: TypedExpr)
  case Panic(message: String)
  case Exit(code: TypedExpr)
  case Block(statements: ArrayBuffer[TypedStmt], value: TypedExpr)
  // Without an else, otherwise is a Unit.
  case If(condition: TypedExpr, body: TypedExpr, otherwise: TypedExpr)
  // A never if the condition is the literal true and no break leaves the loop, otherwise a unit.
  case While(condition: TypedExpr, body: TypedExpr)
  case Return(value: TypedExpr)
  case Break
  case Continue

case class TypedStmt(pos: errors.Pos, kind: TypedStmtKind)

enum TypedStmtKind:
  // Also the first value of a let or var. op is the + of a +=, and None for a plain =.
  case Assign(local: Int, op: Option[ops.BinaryOp], value: TypedExpr)
  // Also a let _. The value is not used.
  case Expression(value: TypedExpr)

// A parameter, let or var.
case class LocalVar(typeId: Int, mutable: Boolean)

// The first paramCount locals are the parameters. body is a Block.
// The C output needs the name.
case class TypedFunction(
  name: String,
  paramCount: Int,
  locals: ArrayBuffer[LocalVar],
  returnType: Int,
  body: TypedExpr
)

// In source order.
case class TypedProgram(functions: ArrayBuffer[TypedFunction])

// As written in the source.
def typeName(typeId: Int): String =
  if typeId == intType then "int"
  else if typeId == unitType then "unit"
  else if typeId == neverType then "never"
  else if typeId == boolType then "bool"
  else errors.fail(errors.emptyPos(0, 1, 1), "internal error: type without a name")
