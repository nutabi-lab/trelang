package treeprinter

import scala.collection.mutable.ArrayBuffer

// Prints the syntax tree in a form close to the source, without positions.
// Every operator gets parentheses, so the output shows how operators were grouped.
// Each statement of a function is on a line of its own; blocks inside it are on one line.

def printProgram(out: StringBuilder, program: tree.Program): Unit =
  var i = 0
  while i < program.functions.length do
    printFunction(out, program.functions(i))
    i += 1

def printStmt(out: StringBuilder, stmt: tree.Stmt): Unit =
  stmt.kind match
    case tree.StmtKind.Declare(mutable, name, declaredType, value) =>
      out.append(if mutable then "var " else "let ")
      out.append(name)
      printDeclaredType(out, declaredType)
      out.append(" = ")
      printExpr(out, value)
    case tree.StmtKind.Assign(target, op, value) =>
      printExpr(out, target)
      out.append(" ")
      printAssignOp(out, op)
      out.append("= ")
      printExpr(out, value)
    case tree.StmtKind.Expression(value) => printExpr(out, value)

def printExpr(out: StringBuilder, expr: tree.Expr): Unit =
  expr.kind match
    case tree.ExprKind.IntLiteral(text) => out.append(text)
    case tree.ExprKind.BoolLiteral(value) => out.append(if value then "true" else "false")
    case tree.ExprKind.StringLiteral(value) => printString(out, value)
    case tree.ExprKind.Unit => out.append("()")
    case tree.ExprKind.Name(name, _) => out.append(name)
    case tree.ExprKind.Negate(_, operand) =>
      out.append("(-")
      printOperand(out, operand)
      out.append(")")
    case tree.ExprKind.Not(operand) =>
      out.append("(!")
      printOperand(out, operand)
      out.append(")")
    case tree.ExprKind.Binary(op, _, left, right) => printInfix(out, ops.symbol(op), left, right)
    case tree.ExprKind.And(left, right) => printInfix(out, "&&", left, right)
    case tree.ExprKind.Or(left, right) => printInfix(out, "||", left, right)
    case tree.ExprKind.Call(callee, arguments) =>
      printOperand(out, callee)
      out.append("(")
      printArguments(out, arguments)
      out.append(")")
    case tree.ExprKind.Nested(block) => printBlock(out, block)
    case tree.ExprKind.If(condition, body, otherwise) =>
      out.append("if ")
      printOperand(out, condition)
      out.append(" ")
      printBlock(out, body)
      printElse(out, otherwise)
    case tree.ExprKind.While(condition, body) =>
      out.append("while ")
      printExpr(out, condition)
      out.append(" ")
      printBlock(out, body)
    case tree.ExprKind.Break => out.append("break")
    case tree.ExprKind.Continue => out.append("continue")
    case tree.ExprKind.Return(value) =>
      out.append("return")
      printReturnValue(out, value)

// With the same escapes as in the source.
def printString(out: StringBuilder, value: String): Unit =
  out.append("\"")
  var i = 0
  while i < value.length() do
    printChar(out, value.charAt(i))
    i += 1
  out.append("\"")

private def printFunction(out: StringBuilder, function: tree.FunctionDecl): Unit =
  out.append("fn ")
  out.append(function.name)
  out.append("(")
  printParameters(out, function.parameters)
  out.append(")")
  printReturnType(out, function.returnType)
  out.append("\n")
  printBody(out, function.body)

private def printParameters(out: StringBuilder, parameters: ArrayBuffer[tree.Parameter]): Unit =
  var i = 0
  while i < parameters.length do
    if i > 0 then out.append(", ")
    printParameter(out, parameters(i))
    i += 1

private def printParameter(out: StringBuilder, parameter: tree.Parameter): Unit =
  out.append(parameter.name)
  out.append(": ")
  out.append(parameter.paramType.name)

private def printReturnType(out: StringBuilder, returnType: Option[tree.TypeName]): Unit =
  returnType match
    case Some(typeName) =>
      out.append(" -> ")
      out.append(typeName.name)
    case None =>

private def printBody(out: StringBuilder, body: tree.Block): Unit =
  var i = 0
  while i < body.statements.length do
    out.append("  ")
    printStmt(out, body.statements(i))
    out.append("\n")
    i += 1

private def printDeclaredType(out: StringBuilder, declaredType: Option[tree.TypeName]): Unit =
  declaredType match
    case Some(typeName) =>
      out.append(": ")
      out.append(typeName.name)
    case None =>

private def printAssignOp(out: StringBuilder, op: Option[ops.BinaryOp]): Unit =
  op match
    case Some(binary) => out.append(ops.symbol(binary))
    case None =>

private def printBlock(out: StringBuilder, block: tree.Block): Unit =
  out.append("{ ")
  var i = 0
  while i < block.statements.length do
    if i > 0 then out.append("; ")
    printStmt(out, block.statements(i))
    i += 1
  if i > 0 then out.append(" ")
  out.append("}")

private def printElse(out: StringBuilder, otherwise: Option[tree.Expr]): Unit =
  otherwise match
    case Some(expr) =>
      out.append(" else ")
      printExpr(out, expr)
    case None =>

private def printChar(out: StringBuilder, char: Char): Unit =
  char match
    case '\n' => out.append("\\n")
    case '\t' => out.append("\\t")
    case '\r' => out.append("\\r")
    case '\\' => out.append("\\\\")
    case '"' => out.append("\\\"")
    case _ => out.append(char)

private def printReturnValue(out: StringBuilder, value: Option[tree.Expr]): Unit =
  value match
    case Some(expr) =>
      out.append(" ")
      printExpr(out, expr)
    case None =>

private def printInfix(out: StringBuilder, symbol: String, left: tree.Expr, right: tree.Expr): Unit =
  out.append("(")
  printOperand(out, left)
  out.append(" ")
  out.append(symbol)
  out.append(" ")
  printOperand(out, right)
  out.append(")")

// A return takes everything after it, so as an operand or a condition it needs parentheses.
private def printOperand(out: StringBuilder, expr: tree.Expr): Unit =
  expr.kind match
    case tree.ExprKind.Return(_) =>
      out.append("(")
      printExpr(out, expr)
      out.append(")")
    case _ => printExpr(out, expr)

private def printArguments(out: StringBuilder, arguments: ArrayBuffer[tree.Expr]): Unit =
  var i = 0
  while i < arguments.length do
    if i > 0 then out.append(", ")
    printExpr(out, arguments(i))
    i += 1
