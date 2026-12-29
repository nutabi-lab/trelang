import scala.collection.mutable.ArrayBuffer

// Prints the syntax tree in a form close to the source, without positions.
// Every Add gets parentheses, so the output shows how operators were grouped.

def printProgram(out: StringBuilder, program: Program): Unit =
  var i = 0
  while i < program.functions.length do
    printFunction(out, program.functions(i))
    i += 1

def printFunction(out: StringBuilder, function: FunctionDecl): Unit =
  out.append("fn ")
  out.append(function.name)
  out.append("(")
  printParameters(out, function.parameters)
  out.append(") -> ")
  out.append(function.returnType.name)
  out.append("\n")
  printBody(out, function.body)

def printParameters(out: StringBuilder, parameters: ArrayBuffer[Parameter]): Unit =
  var i = 0
  while i < parameters.length do
    if i > 0 then out.append(", ")
    printParameter(out, parameters(i))
    i += 1

def printParameter(out: StringBuilder, parameter: Parameter): Unit =
  out.append(parameter.name)
  out.append(": ")
  out.append(parameter.paramType.name)

def printBody(out: StringBuilder, body: ArrayBuffer[Stmt]): Unit =
  var i = 0
  while i < body.length do
    out.append("  ")
    printStmt(out, body(i))
    out.append("\n")
    i += 1

def printStmt(out: StringBuilder, stmt: Stmt): Unit =
  stmt.kind match
    case StmtKind.Return(value) =>
      out.append("return ")
      printExpr(out, value)

def printExpr(out: StringBuilder, expr: Expr): Unit =
  expr.kind match
    case ExprKind.IntLiteral(text) => out.append(text)
    case ExprKind.Name(name) => out.append(name)
    case ExprKind.Add(left, right) =>
      out.append("(")
      printExpr(out, left)
      out.append(" + ")
      printExpr(out, right)
      out.append(")")
    case ExprKind.Call(callee, arguments) =>
      printExpr(out, callee)
      out.append("(")
      printArguments(out, arguments)
      out.append(")")

def printArguments(out: StringBuilder, arguments: ArrayBuffer[Expr]): Unit =
  var i = 0
  while i < arguments.length do
    if i > 0 then out.append(", ")
    printExpr(out, arguments(i))
    i += 1
