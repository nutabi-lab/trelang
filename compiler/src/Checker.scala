package checker

import scala.collection.mutable.{ArrayBuffer, LinkedHashMap}

// Checks names, types and argument counts, and builds the typed tree.
// file is only for the error about a missing main, which has no better position.
def check(program: tree.Program, file: Int): typed.TypedProgram =
  Checker(program, file).checkProgram()

// params maps each parameter's name to its index in paramTypes.
private case class Signature(
  params: LinkedHashMap[String, Int],
  paramTypes: ArrayBuffer[Int],
  returnType: Int
)

// What a name refers to.
private enum Binding:
  case Local(index: Int)
  case Function(index: Int)

private class Checker(program: tree.Program, file: Int):
  val functionIndexes = LinkedHashMap[String, Int]()
  val signatures = ArrayBuffer[Signature]()
  // The locals of the function being checked.
  var locals = LinkedHashMap[String, Int]()
  var localTypes = ArrayBuffer[Int]()

  // Functions may be used before they are declared, so all signatures come first.
  def checkProgram(): typed.TypedProgram =
    collectSignatures()
    checkMain()
    checkFunctions()

  // Signatures

  def collectSignatures(): Unit =
    for function <- program.functions do
      declareFunction(function)
      signatures.append(signatureOf(function))

  def declareFunction(function: tree.FunctionDecl): Unit =
    if functionIndexes.contains(function.name) then
      failName(function.pos, "duplicate function", function.name)
    functionIndexes(function.name) = functionIndexes.size

  def signatureOf(function: tree.FunctionDecl): Signature =
    val params = LinkedHashMap[String, Int]()
    val paramTypes = ArrayBuffer[Int]()
    for param <- function.parameters do
      declareParameter(params, param)
      paramTypes.append(typeId(param.paramType))
    Signature(params, paramTypes, returnTypeOf(function))

  def returnTypeOf(function: tree.FunctionDecl): Int = function.returnType match
    case Some(typeName) => typeId(typeName)
    case None => errors.fail(function.pos, "functions without -> are not supported yet")

  def declareParameter(params: LinkedHashMap[String, Int], param: tree.Parameter): Unit =
    if params.contains(param.name) then
      failName(param.pos, "duplicate parameter", param.name)
    params(param.name) = params.size

  // main(args: []str) must wait until there are slices.
  def checkMain(): Unit =
    if !functionIndexes.contains("main") then
      errors.fail(errors.Pos(file, 1, 1), "missing function main")
    val index = functionIndexes("main")
    if !signatures(index).params.isEmpty then
      errors.fail(program.functions(index).pos, "main cannot have parameters")

  // Functions

  def checkFunctions(): typed.TypedProgram =
    val functions = ArrayBuffer[typed.TypedFunction]()
    for index <- 0 until program.functions.length do functions.append(checkFunction(index))
    typed.TypedProgram(functions)

  def checkFunction(index: Int): typed.TypedFunction =
    val function = program.functions(index)
    val signature = signatures(index)
    enterFunction(signature)
    checkReturns(function)
    val body = checkBody(function.body, signature.returnType)
    val vars = ArrayBuffer[typed.LocalVar]()
    for paramType <- signature.paramTypes do vars.append(typed.LocalVar(paramType, false))
    typed.TypedFunction(function.name, vars.length, vars, signature.returnType, body)

  // Shares the signature's own collections, so nothing may be added to them.
  def enterFunction(signature: Signature): Unit =
    locals = signature.params
    localTypes = signature.paramTypes

  // return is the only statement so far, so only an empty body lacks one.
  def checkReturns(function: tree.FunctionDecl): Unit =
    if function.body.statements.isEmpty then
      failName(function.pos, "missing return statement", function.name)

  // Statements

  def checkBody(body: tree.Block, returnType: Int): typed.TypedExpr =
    val statements = ArrayBuffer[typed.TypedStmt]()
    val last = body.statements.length - 1
    for i <- 0 until last do
      val value = checkStmt(body.statements(i), returnType)
      statements.append(typed.TypedStmt(value.pos, typed.TypedStmtKind.Expression(value)))
    val value = checkStmt(body.statements(last), returnType)
    typed.TypedExpr(body.pos, value.typeId, typed.TypedExprKind.Block(statements, value))

  def checkStmt(stmt: tree.Stmt, returnType: Int): typed.TypedExpr = stmt.kind match
    case tree.StmtKind.Expression(value) => checkReturn(value, returnType)
    case _ => errors.fail(stmt.pos, "statement not supported yet")

  def checkReturn(expr: tree.Expr, returnType: Int): typed.TypedExpr = expr.kind match
    case tree.ExprKind.Return(value) =>
      if value.isEmpty then errors.fail(expr.pos, "return without a value not supported yet")
      typed.TypedExpr(expr.pos, typed.neverType, typed.TypedExprKind.Return(checkExprOfType(value.get, returnType)))
    case _ => errors.fail(expr.pos, "statement not supported yet")

  // Expressions

  def checkExpr(expr: tree.Expr): typed.TypedExpr = expr.kind match
    case tree.ExprKind.IntLiteral(text) => checkIntLiteral(expr.pos, text)
    case tree.ExprKind.Name(name) => checkName(expr.pos, name)
    case tree.ExprKind.Negate(operand) =>
      checkBinary(expr.pos, ops.BinaryOp.Sub, tree.Expr(expr.pos, tree.ExprKind.IntLiteral("0")), operand)
    case tree.ExprKind.Binary(op, left, right) =>
      checkBinary(expr.pos, op, left, right)
    case tree.ExprKind.Call(callee, arguments) => checkCall(expr.pos, callee, arguments)
    case _ => errors.fail(expr.pos, "expression not supported yet")

  // Cannot fail while int is the only type.
  def checkExprOfType(expr: tree.Expr, expected: Int): typed.TypedExpr =
    val checked = checkExpr(expr)
    if checked.typeId != expected then errors.fail(expr.pos, "mismatched type")
    checked

  def checkIntLiteral(pos: errors.Pos, text: String): typed.TypedExpr =
    typed.TypedExpr(pos, typed.intType, typed.TypedExprKind.IntLiteral(parseInt(pos, text)))

  def checkName(pos: errors.Pos, name: String): typed.TypedExpr = lookup(pos, name) match
    case Binding.Local(index) => typed.TypedExpr(pos, localTypes(index), typed.TypedExprKind.Local(index))
    case Binding.Function(_) => failName(pos, "function is not a value", name)

  def checkBinary(pos: errors.Pos, op: ops.BinaryOp, left: tree.Expr, right: tree.Expr): typed.TypedExpr =
    val checkedLeft = checkExprOfType(left, typed.intType)
    val checkedRight = checkExprOfType(right, typed.intType)
    typed.TypedExpr(pos, typed.intType, typed.TypedExprKind.Binary(op, checkedLeft, checkedRight))

  def checkCall(pos: errors.Pos, callee: tree.Expr, arguments: ArrayBuffer[tree.Expr]): typed.TypedExpr =
    val name = calleeName(callee)
    val index = calleeIndex(callee.pos, name)
    val signature = signatures(index)
    checkArgumentCount(pos, name, arguments, signature)
    val checkedArguments = checkArguments(arguments, signature.paramTypes)
    typed.TypedExpr(pos, signature.returnType, typed.TypedExprKind.Call(index, checkedArguments))

  def calleeName(callee: tree.Expr): String = callee.kind match
    case tree.ExprKind.Name(name) => name
    case _ => errors.fail(callee.pos, "not a function")

  def calleeIndex(pos: errors.Pos, name: String): Int = lookup(pos, name) match
    case Binding.Function(index) => index
    case Binding.Local(_) => failName(pos, "parameter cannot be called", name)

  def checkArgumentCount(
    pos: errors.Pos,
    name: String,
    arguments: ArrayBuffer[tree.Expr],
    signature: Signature
  ): Unit =
    if arguments.length != signature.paramTypes.length then
      failName(pos, "mismatched argument count", name)

  // Expects as many arguments as paramTypes.
  def checkArguments(
    arguments: ArrayBuffer[tree.Expr],
    paramTypes: ArrayBuffer[Int]
  ): ArrayBuffer[typed.TypedExpr] =
    val checked = ArrayBuffer[typed.TypedExpr]()
    for i <- 0 until arguments.length do
      checked.append(checkExprOfType(arguments(i), paramTypes(i)))
    checked

  // Names

  // A local hides a function with the same name.
  def lookup(pos: errors.Pos, name: String): Binding =
    if locals.contains(name) then Binding.Local(locals(name))
    else if functionIndexes.contains(name) then Binding.Function(functionIndexes(name))
    else failName(pos, "undefined name", name)

// Joins strings here only, because tre has no + on str.
private def failName(pos: errors.Pos, message: String, name: String): Nothing =
  errors.fail(pos, message + ": " + name)

private def typeId(typeName: tree.TypeName): Int = typeName.name match
  case "int" => typed.intType
  case _ => failName(typeName.pos, "undefined type", typeName.name)

private def parseInt(pos: errors.Pos, text: String): Long =
  val start = if text(0) == '-' then 1 else 0
  val failMessage = if start == 0 then "number too large" else "number too small"
  var value = 0L
  for idx <- start until text.length() do
    val digit = text(idx) - '0'
    // Checked before the multiplication, which could overflow.
    if value < (Long.MinValue + digit) / 10 then failName(pos, failMessage, text)
    value = value * 10 - digit
  if start == 1 then value
  else if value == Long.MinValue then failName(pos, failMessage, text)
  else -value
