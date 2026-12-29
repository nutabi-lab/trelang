package treeprinter

import scala.collection.mutable.ArrayBuffer

// Prints the syntax tree in a form close to the source, without positions.
// Every operator gets parentheses, so the output shows how operators were grouped.

def printProgram(out: StringBuilder, program: tree.Program): Unit =
  var i = 0
  while i < program.functions.length do
    printFunction(out, program.functions(i))
    i += 1

private def printFunction(out: StringBuilder, function: tree.FunctionDecl): Unit =
  out.append("fn ")
  out.append(function.name)
  out.append("(")
  printParameters(out, function.parameters)
  out.append(") -> ")
  out.append(function.returnType.name)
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

private def printBody(out: StringBuilder, body: ArrayBuffer[tree.Stmt]): Unit =
  var i = 0
  while i < body.length do
    out.append("  ")
    printStmt(out, body(i))
    out.append("\n")
    i += 1

def printStmt(out: StringBuilder, stmt: tree.Stmt): Unit =
  stmt.kind match
    case tree.StmtKind.Return(value) =>
      out.append("return ")
      printExpr(out, value)

def printExpr(out: StringBuilder, expr: tree.Expr): Unit =
  expr.kind match
    case tree.ExprKind.IntLiteral(text) => out.append(text)
    case tree.ExprKind.Name(name) => out.append(name)
    case tree.ExprKind.Negate(operand) =>
      out.append("(-")
      printExpr(out, operand)
      out.append(")")
    case tree.ExprKind.Binary(op, left, right) =>
      out.append("(")
      printExpr(out, left)
      out.append(" ")
      out.append(ops.symbol(op))
      out.append(" ")
      printExpr(out, right)
      out.append(")")
    case tree.ExprKind.Call(callee, arguments) =>
      printExpr(out, callee)
      out.append("(")
      printArguments(out, arguments)
      out.append(")")

private def printArguments(out: StringBuilder, arguments: ArrayBuffer[tree.Expr]): Unit =
  var i = 0
  while i < arguments.length do
    if i > 0 then out.append(", ")
    printExpr(out, arguments(i))
    i += 1
