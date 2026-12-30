package tree

import scala.collection.mutable.ArrayBuffer

// The syntax tree: what the parser builds and the checker reads.
// Each pos is where the checker reports an error about that node.

// pos covers the whole expression, with any parentheses around it.
case class Expr(pos: errors.Pos, kind: ExprKind)

enum ExprKind:
  // Kept as text, so the checker can reject a literal that is too large.
  // Includes a - directly before the number.
  case IntLiteral(text: String)
  case BoolLiteral(value: Boolean)
  // The value, one character per byte. Only the argument of panic may be one so far.
  case StringLiteral(value: String)
  // The value ().
  case Unit
  // namePos is the name alone, without the parentheses that the Expr's pos covers.
  case Name(name: String, namePos: errors.Pos)
  // opPos is the -.
  case Negate(opPos: errors.Pos, operand: Expr)
  case Not(operand: Expr)
  // opPos is the operator.
  case Binary(op: ops.BinaryOp, opPos: errors.Pos, left: Expr, right: Expr)
  case And(left: Expr, right: Expr)
  case Or(left: Expr, right: Expr)
  case Call(callee: Expr, arguments: ArrayBuffer[Expr])
  case Nested(block: Block)
  // otherwise is a Nested or, for an else if, another If.
  case If(condition: Expr, body: Block, otherwise: Option[Expr])
  case While(condition: Expr, body: Block)
  case Return(value: Option[Expr])
  case Break
  case Continue

// pos is from the { to the }. If the last statement is an Expression, it is the block's value.
case class Block(pos: errors.Pos, statements: ArrayBuffer[Stmt])

// pos is the name or _ of a Declare, the = or += of an Assign, and the pos of an Expression's value.
case class Stmt(pos: errors.Pos, kind: StmtKind)

enum StmtKind:
  // let, or var if mutable. The name is _ when let throws the value away.
  case Declare(mutable: Boolean, name: String, declaredType: Option[TypeName], value: Expr)
  // op is the + of a +=, and None for a plain =. The checker decides which targets are allowed.
  case Assign(target: Expr, op: Option[ops.BinaryOp], value: Expr)
  case Expression(value: Expr)

case class TypeName(pos: errors.Pos, name: String)

// pos is the name.
case class Parameter(pos: errors.Pos, name: String, paramType: TypeName)

// pos is the name, not the fn keyword. returnType is None without a ->.
case class FunctionDecl(
  pos: errors.Pos,
  name: String,
  parameters: ArrayBuffer[Parameter],
  returnType: Option[TypeName],
  body: Block
)

case class Program(functions: ArrayBuffer[FunctionDecl])
