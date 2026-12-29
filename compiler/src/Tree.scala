package tree

import scala.collection.mutable.ArrayBuffer

// The syntax tree: what the parser builds and the checker reads.
// Each pos is where the checker reports an error about that node.

// pos is the operator of a Binary, the callee's pos for a Call, and otherwise the first character.
case class Expr(pos: errors.Pos, kind: ExprKind)

enum ExprKind:
  // Kept as text, so the checker can reject a literal that is too large.
  // Includes a - directly before the number.
  case IntLiteral(text: String)
  case Name(name: String)
  case Negate(operand: Expr)
  case Binary(op: ops.BinaryOp, left: Expr, right: Expr)
  case Call(callee: Expr, arguments: ArrayBuffer[Expr])

// pos is the keyword.
case class Stmt(pos: errors.Pos, kind: StmtKind)

enum StmtKind:
  case Return(value: Expr)

case class TypeName(pos: errors.Pos, name: String)

// pos is the name.
case class Parameter(pos: errors.Pos, name: String, paramType: TypeName)

// pos is the name, not the fn keyword.
case class FunctionDecl(
  pos: errors.Pos,
  name: String,
  parameters: ArrayBuffer[Parameter],
  returnType: TypeName,
  body: ArrayBuffer[Stmt]
)

case class Program(functions: ArrayBuffer[FunctionDecl])
