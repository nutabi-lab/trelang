package tree

import scala.collection.mutable.ArrayBuffer

// The syntax tree: what the parser builds and the checker reads.
// Each pos is where the checker reports an error about that node.

// pos is the operator of a Binary, And or Or, the callee's pos for a Call, and otherwise the first
// character: the keyword of a Return, If, While, Break or Continue, and the { of a block.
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
  case Name(name: String)
  case Negate(operand: Expr)
  case Not(operand: Expr)
  case Binary(op: ops.BinaryOp, left: Expr, right: Expr)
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

// pos is the {. If the last statement is an Expression, it is the block's value.
case class Block(pos: errors.Pos, statements: ArrayBuffer[Stmt])

// pos is the keyword of a Declare, the = or += of an Assign, and the pos of an Expression's value.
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
