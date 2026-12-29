package ops

// The binary operators, shared by the trees and the intermediate representation.
// && and || are not here, because they do not always run their right side.
enum BinaryOp:
  case Add, Sub, Mul, Div, Rem
  case ShiftLeft, ShiftRight
  case BitAnd, BitXor, BitOr
  case Equal, NotEqual
  case Less, LessEqual, Greater, GreaterEqual

// As written in the source.
def symbol(op: BinaryOp): String = op match
  case BinaryOp.Add => "+"
  case BinaryOp.Sub => "-"
  case BinaryOp.Mul => "*"
  case BinaryOp.Div => "/"
  case BinaryOp.Rem => "%"
  case BinaryOp.ShiftLeft => "<<"
  case BinaryOp.ShiftRight => ">>"
  case BinaryOp.BitAnd => "&"
  case BinaryOp.BitXor => "^"
  case BinaryOp.BitOr => "|"
  case BinaryOp.Equal => "=="
  case BinaryOp.NotEqual => "!="
  case BinaryOp.Less => "<"
  case BinaryOp.LessEqual => "<="
  case BinaryOp.Greater => ">"
  case BinaryOp.GreaterEqual => ">="
