package typed

import scala.collection.mutable.ArrayBuffer

// The typed tree: what the checker builds and the next stage reads.
// Names are resolved to indexes, and every expression has a type.

// Types are ids. int is the only one so far.
val intType = 0

case class TypedExpr(pos: errors.Pos, typeId: Int, kind: TypedExprKind)

enum TypedExprKind:
  case IntLiteral(value: Long)
  // Parameters are locals 0 to n-1; let and var will follow them.
  case Local(index: Int)
  case Binary(op: ops.BinaryOp, left: TypedExpr, right: TypedExpr)
  // function is an index into TypedProgram.functions.
  case Call(function: Int, arguments: ArrayBuffer[TypedExpr])

case class TypedStmt(pos: errors.Pos, kind: TypedStmtKind)

enum TypedStmtKind:
  case Return(value: TypedExpr)

// The C output needs the name.
case class TypedFunction(
  name: String,
  paramTypes: ArrayBuffer[Int],
  returnType: Int,
  body: ArrayBuffer[TypedStmt]
)

// In source order.
case class TypedProgram(functions: ArrayBuffer[TypedFunction])
