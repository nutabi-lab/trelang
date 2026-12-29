package typed

import scala.collection.mutable.ArrayBuffer

// The typed tree: what the checker builds and the next stage reads.
// Names are resolved to indexes, and every expression has a type.
// Nothing is optional: where the source leaves out a value, there is a Unit.

// Types are ids.
val intType = 0
val unitType = 1
val neverType = 2

case class TypedExpr(pos: errors.Pos, typeId: Int, kind: TypedExprKind)

enum TypedExprKind:
  case IntLiteral(value: Long)
  // The value ().
  case Unit
  // An index into TypedFunction.locals.
  case Local(index: Int)
  case Binary(op: ops.BinaryOp, left: TypedExpr, right: TypedExpr)
  // function is an index into TypedProgram.functions.
  case Call(function: Int, arguments: ArrayBuffer[TypedExpr])
  case PrintInt(value: TypedExpr)
  case Block(statements: ArrayBuffer[TypedStmt], value: TypedExpr)
  case Return(value: TypedExpr)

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
  else errors.fail(errors.Pos(0, 1, 1), "internal error: type without a name")
