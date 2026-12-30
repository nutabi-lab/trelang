package checker

import scala.collection.mutable.{ArrayBuffer, LinkedHashMap}

// Checks names, types and argument counts, and builds the typed tree.
// file is only for the error about a missing main, which has no better position.
def check(program: tree.Program, file: Int): typed.TypedProgram =
  Checker(program, file).checkProgram()

private case class Signature(
  paramNames: ArrayBuffer[String],
  paramTypes: ArrayBuffer[Int],
  returnType: Int
)

// What a name refers to.
private enum Binding:
  case Local(index: Int)
  case Function(index: Int)
  case BuiltIn

// No expected type.
private val noType = -1

private class Checker(program: tree.Program, file: Int):
  val functionIndexes = LinkedHashMap[String, Int]()
  val signatures = ArrayBuffer[Signature]()
  // These belong to the function being checked.
  var locals = ArrayBuffer[typed.LocalVar]()
  // Maps a name to its index in locals, innermost scope last.
  var scopes = ArrayBuffer[LinkedHashMap[String, Int]]()
  var returnType = noType
  // One for each loop around the code being checked, innermost last: whether it has a break.
  var loopBreaks = ArrayBuffer[Boolean]()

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
    if isBuiltIn(function.name) then
      failName(function.pos, "cannot define built-in function", function.name)
    if functionIndexes.contains(function.name) then
      failName(function.pos, "duplicate function", function.name)
    functionIndexes(function.name) = functionIndexes.size

  def signatureOf(function: tree.FunctionDecl): Signature =
    val paramNames = ArrayBuffer[String]()
    val paramTypes = ArrayBuffer[Int]()
    for param <- function.parameters do
      if paramNames.contains(param.name) then failName(param.pos, "duplicate parameter", param.name)
      paramNames.append(param.name)
      paramTypes.append(valueTypeId(param.paramType))
    Signature(paramNames, paramTypes, returnTypeOf(function))

  def returnTypeOf(function: tree.FunctionDecl): Int = function.returnType match
    case Some(typeName) => typeId(typeName)
    case None => typed.unitType

  // main(args: []str) must wait until there are slices.
  def checkMain(): Unit =
    if !functionIndexes.contains("main") then
      errors.fail(errors.emptyPos(file, 1, 1), "missing function main")
    val index = functionIndexes("main")
    if !signatures(index).paramNames.isEmpty then
      errors.fail(program.functions(index).pos, "main cannot have parameters")
    if signatures(index).returnType != typed.intType then
      errors.fail(program.functions(index).pos, "main must return int")

  // Functions

  def checkFunctions(): typed.TypedProgram =
    val functions = ArrayBuffer[typed.TypedFunction]()
    for index <- 0 until program.functions.length do functions.append(checkFunction(index))
    typed.TypedProgram(functions)

  def checkFunction(index: Int): typed.TypedFunction =
    val function = program.functions(index)
    val signature = signatures(index)
    enterFunction(signature)
    // Not checkBlock: the body shares the parameters' scope.
    val body = checkBlockContents(function.body, returnType)
    // checkBlockContents has checked the value, so a type that does not fit means there is none.
    if !fits(body.typeId, returnType) then failName(function.pos, missingValue(returnType), function.name)
    typed.TypedFunction(function.name, signature.paramTypes.length, locals, returnType, body)

  def enterFunction(signature: Signature): Unit =
    locals = ArrayBuffer[typed.LocalVar]()
    scopes = ArrayBuffer[LinkedHashMap[String, Int]]()
    returnType = signature.returnType
    loopBreaks = ArrayBuffer[Boolean]()
    openScope()
    for i <- 0 until signature.paramNames.length do
      declareLocal(signature.paramNames(i), signature.paramTypes(i), false)

  // Blocks

  def checkBlock(block: tree.Block, expected: Int): typed.TypedExpr =
    openScope()
    val checked = checkBlockContents(block, expected)
    closeScope()
    checked

  def checkBlockContents(block: tree.Block, expected: Int): typed.TypedExpr =
    val trailing = trailingValue(block)
    val count = if trailing.isEmpty then block.statements.length else block.statements.length - 1
    val statements = ArrayBuffer[typed.TypedStmt]()
    var isNever = false
    for i <- 0 until count do
      if checkStmt(block.statements(i), isNever, statements) == typed.neverType then isNever = true
    val value =
      if isNever then checkUnreachedValue(block.pos, trailing)
      else checkBlockValue(block.pos, trailing, expected)
    val blockType = if isNever then typed.neverType else value.typeId
    typed.TypedExpr(block.pos, blockType, typed.TypedExprKind.Block(statements, value))

  def trailingValue(block: tree.Block): Option[tree.Expr] =
    if block.statements.isEmpty then None
    else
      block.statements(block.statements.length - 1).kind match
        case tree.StmtKind.Expression(value) => Some(value)
        case _ => None

  def checkBlockValue(blockPos: errors.Pos, value: Option[tree.Expr], expected: Int): typed.TypedExpr =
    value match
      case Some(expr) => checkExprExpecting(expr, expected)
      case None => unitValue(blockPos)

  // A value after a never statement is never reached, so it must be one that can be left unused.
  def checkUnreachedValue(blockPos: errors.Pos, value: Option[tree.Expr]): typed.TypedExpr =
    value match
      case Some(expr) => checkUnusedValue(expr, true)
      case None => unitValue(blockPos)

  // Statements

  // Appends the typed statement and returns its type.
  // afterNever is whether a statement before it in the block is never.
  def checkStmt(
    stmt: tree.Stmt,
    afterNever: Boolean,
    statements: ArrayBuffer[typed.TypedStmt]
  ): Int = stmt.kind match
    case tree.StmtKind.Expression(value) =>
      val checked = checkUnusedValue(value, afterNever)
      statements.append(expressionStmt(stmt.pos, checked))
      checked.typeId
    case tree.StmtKind.Declare(mutable, name, declaredType, value) =>
      if name == "_" then statements.append(checkDiscard(stmt.pos, declaredType, value))
      else statements.append(checkVariable(stmt.pos, mutable, name, declaredType, value))
      typed.unitType
    case tree.StmtKind.Assign(target, op, value) =>
      statements.append(checkAssign(stmt.pos, target, op, value))
      typed.unitType

  // Nothing takes the value, so it must be a unit or never.
  def checkUnusedValue(expr: tree.Expr, afterNever: Boolean): typed.TypedExpr =
    val checked = checkExpr(expr, noType)
    if !fits(checked.typeId, typed.unitType) then errors.fail(expr.pos, unusedValue(afterNever))
    checked

  def checkDiscard(
    pos: errors.Pos,
    declaredType: Option[tree.TypeName],
    value: tree.Expr
  ): typed.TypedStmt =
    expressionStmt(pos, checkExprExpecting(value, declaredTypeId(declaredType)))

  def checkVariable(
    pos: errors.Pos,
    mutable: Boolean,
    name: String,
    declaredType: Option[tree.TypeName],
    value: tree.Expr
  ): typed.TypedStmt =
    if scopes(scopes.length - 1).contains(name) then failName(pos, "duplicate variable", name)
    val expected = declaredTypeId(declaredType)
    // Before the name is declared, so the value cannot use it.
    val checked = checkExprExpecting(value, expected)
    if expected == noType && checked.typeId == typed.neverType then
      failName(value.pos, "variable needs a type, because its value is never", name)
    val local = declareLocal(name, if expected == noType then checked.typeId else expected, mutable)
    typed.TypedStmt(pos, typed.TypedStmtKind.Assign(local, None, checked))

  def declaredTypeId(declaredType: Option[tree.TypeName]): Int = declaredType match
    case Some(typeName) => valueTypeId(typeName)
    case None => noType

  def checkAssign(
    pos: errors.Pos,
    target: tree.Expr,
    op: Option[ops.BinaryOp],
    value: tree.Expr
  ): typed.TypedStmt =
    val local = checkTarget(target)
    val localType = locals(local).typeId
    // Every compound operator takes ints.
    if !op.isEmpty then requireType(target.pos, localType, typed.intType)
    val checked = checkExprOfType(value, localType)
    typed.TypedStmt(pos, typed.TypedStmtKind.Assign(local, op, checked))

  // Returns the index of the var that the target names.
  def checkTarget(target: tree.Expr): Int = target.kind match
    case tree.ExprKind.Name(name, _) => checkVarName(target.pos, name)
    case _ => errors.fail(target.pos, "cannot assign to this expression")

  def checkVarName(pos: errors.Pos, name: String): Int = lookup(pos, name) match
    case Binding.Local(index) =>
      if !locals(index).mutable then failName(pos, "cannot assign to a let or parameter", name)
      index
    case Binding.Function(_) | Binding.BuiltIn => failName(pos, "cannot assign to a function", name)

  // Expressions

  // expected is passed down into blocks, but the result may have another type.
  def checkExpr(expr: tree.Expr, expected: Int): typed.TypedExpr = expr.kind match
    case tree.ExprKind.IntLiteral(text) => checkIntLiteral(expr.pos, text)
    case tree.ExprKind.BoolLiteral(value) => boolValue(expr.pos, value)
    case tree.ExprKind.StringLiteral(_) =>
      errors.fail(expr.pos, "a string is only allowed as the argument of panic")
    case tree.ExprKind.Unit => unitValue(expr.pos)
    case tree.ExprKind.Name(name, _) => checkName(expr.pos, name)
    case tree.ExprKind.Negate(opPos, operand) => checkNegate(expr.pos, opPos, operand)
    case tree.ExprKind.Not(operand) => checkNot(expr.pos, operand)
    case tree.ExprKind.Binary(op, opPos, left, right) => checkBinary(expr.pos, opPos, op, left, right)
    case tree.ExprKind.And(left, right) => checkAnd(expr.pos, left, right)
    case tree.ExprKind.Or(left, right) => checkOr(expr.pos, left, right)
    case tree.ExprKind.Call(callee, arguments) => checkCall(expr.pos, callee, arguments)
    case tree.ExprKind.Nested(block) => checkBlock(block, expected)
    case tree.ExprKind.If(condition, body, otherwise) =>
      checkIf(expr.pos, condition, body, otherwise, expected)
    case tree.ExprKind.While(condition, body) => checkWhile(expr.pos, condition, body)
    case tree.ExprKind.Return(value) => checkReturn(expr.pos, value)
    case tree.ExprKind.Break => checkBreak(expr.pos)
    case tree.ExprKind.Continue => checkContinue(expr.pos)

  def checkExprOfType(expr: tree.Expr, expected: Int): typed.TypedExpr =
    val checked = checkExpr(expr, expected)
    requireType(expr.pos, checked.typeId, expected)
    checked

  // Like checkExprOfType, but expected may be noType.
  def checkExprExpecting(expr: tree.Expr, expected: Int): typed.TypedExpr =
    if expected == noType then checkExpr(expr, noType)
    else checkExprOfType(expr, expected)

  def checkIntLiteral(pos: errors.Pos, text: String): typed.TypedExpr =
    typed.TypedExpr(pos, typed.intType, typed.TypedExprKind.IntLiteral(parseInt(pos, text)))

  def checkName(pos: errors.Pos, name: String): typed.TypedExpr = lookup(pos, name) match
    case Binding.Local(index) =>
      typed.TypedExpr(pos, locals(index).typeId, typed.TypedExprKind.Local(index))
    case Binding.Function(_) | Binding.BuiltIn => failName(pos, "function is not a value", name)

  // Operators

  def checkNot(pos: errors.Pos, operand: tree.Expr): typed.TypedExpr =
    val checked = checkExprOfType(operand, typed.boolType)
    typed.TypedExpr(pos, typed.boolType, typed.TypedExprKind.Not(checked))

  // -x is 0 - x.
  def checkNegate(pos: errors.Pos, opPos: errors.Pos, operand: tree.Expr): typed.TypedExpr =
    val zero = tree.Expr(pos, tree.ExprKind.IntLiteral("0"))
    checkBinary(pos, opPos, ops.BinaryOp.Sub, zero, operand)

  def checkBinary(
    pos: errors.Pos,
    opPos: errors.Pos,
    op: ops.BinaryOp,
    left: tree.Expr,
    right: tree.Expr
  ): typed.TypedExpr =
    op match
      case ops.BinaryOp.Equal | ops.BinaryOp.NotEqual => checkEquality(pos, opPos, op, left, right)
      case ops.BinaryOp.Less | ops.BinaryOp.LessEqual | ops.BinaryOp.Greater | ops.BinaryOp.GreaterEqual =>
        checkIntOperands(pos, opPos, op, left, right, typed.boolType)
      case _ => checkIntOperands(pos, opPos, op, left, right, typed.intType)

  def checkIntOperands(
    pos: errors.Pos,
    opPos: errors.Pos,
    op: ops.BinaryOp,
    left: tree.Expr,
    right: tree.Expr,
    resultType: Int
  ): typed.TypedExpr =
    val checkedLeft = checkExprOfType(left, typed.intType)
    val checkedRight = checkExprOfType(right, typed.intType)
    typed.TypedExpr(pos, resultType, typed.TypedExprKind.Binary(op, opPos, checkedLeft, checkedRight))

  // The first side that is not never decides the type of the operands.
  def checkEquality(
    pos: errors.Pos,
    opPos: errors.Pos,
    op: ops.BinaryOp,
    left: tree.Expr,
    right: tree.Expr
  ): typed.TypedExpr =
    val checkedLeft = checkExpr(left, noType)
    val leftIsNever = checkedLeft.typeId == typed.neverType
    val checkedRight = checkExprExpecting(right, if leftIsNever then noType else checkedLeft.typeId)
    requireComparable(pos, if leftIsNever then checkedRight.typeId else checkedLeft.typeId)
    typed.TypedExpr(pos, typed.boolType, typed.TypedExprKind.Binary(op, opPos, checkedLeft, checkedRight))

  def requireComparable(pos: errors.Pos, operandType: Int): Unit =
    if !fits(operandType, typed.intType) && operandType != typed.boolType then
      failName(pos, "cannot compare values of type", typed.typeName(operandType))

  def checkAnd(pos: errors.Pos, left: tree.Expr, right: tree.Expr): typed.TypedExpr =
    val checkedLeft = checkExprOfType(left, typed.boolType)
    val checkedRight = checkExprOfType(right, typed.boolType)
    typed.TypedExpr(pos, typed.boolType, typed.TypedExprKind.And(checkedLeft, checkedRight))

  def checkOr(pos: errors.Pos, left: tree.Expr, right: tree.Expr): typed.TypedExpr =
    val checkedLeft = checkExprOfType(left, typed.boolType)
    val checkedRight = checkExprOfType(right, typed.boolType)
    typed.TypedExpr(pos, typed.boolType, typed.TypedExprKind.Or(checkedLeft, checkedRight))

  // If

  def checkIf(
    pos: errors.Pos,
    condition: tree.Expr,
    body: tree.Block,
    otherwise: Option[tree.Expr],
    expected: Int
  ): typed.TypedExpr =
    val checkedCondition = checkExprOfType(condition, typed.boolType)
    // As an expression, the body gets its own scope and has its type compared.
    val branch = tree.Expr(body.pos, tree.ExprKind.Nested(body))
    otherwise match
      case Some(other) => checkIfElse(pos, checkedCondition, branch, other, expected)
      case None => checkIfWithoutElse(pos, checkedCondition, branch, expected)

  def checkIfWithoutElse(
    pos: errors.Pos,
    condition: typed.TypedExpr,
    body: tree.Expr,
    expected: Int
  ): typed.TypedExpr =
    if expected != noType then requireType(pos, typed.unitType, expected)
    val checkedBody = checkExprOfType(body, typed.unitType)
    val kind = typed.TypedExprKind.If(condition, checkedBody, unitValue(pos))
    typed.TypedExpr(pos, typed.unitType, kind)

  def checkIfElse(
    pos: errors.Pos,
    condition: typed.TypedExpr,
    body: tree.Expr,
    otherwise: tree.Expr,
    expected: Int
  ): typed.TypedExpr =
    val first = checkExprExpecting(body, expected)
    val firstIsNever = first.typeId == typed.neverType
    // Without an expected type, the first branch decides it, unless it is never.
    val otherExpected = if firstIsNever then expected else first.typeId
    val second = checkExprExpecting(otherwise, otherExpected)
    val ifType = if firstIsNever then second.typeId else first.typeId
    typed.TypedExpr(pos, ifType, typed.TypedExprKind.If(condition, first, second))

  // Loops

  def checkWhile(pos: errors.Pos, condition: tree.Expr, body: tree.Block): typed.TypedExpr =
    // Before the loop is entered: a break in the condition belongs to the loop outside.
    val checkedCondition = checkExprOfType(condition, typed.boolType)
    loopBreaks.append(false)
    val checkedBody = checkExprOfType(tree.Expr(body.pos, tree.ExprKind.Nested(body)), typed.unitType)
    val hasBreak = loopBreaks.remove(loopBreaks.length - 1)
    val whileType = if isTrueLiteral(condition) && !hasBreak then typed.neverType else typed.unitType
    typed.TypedExpr(pos, whileType, typed.TypedExprKind.While(checkedCondition, checkedBody))

  def checkBreak(pos: errors.Pos): typed.TypedExpr =
    if loopBreaks.isEmpty then errors.fail(pos, "break outside a loop")
    loopBreaks(loopBreaks.length - 1) = true
    typed.TypedExpr(pos, typed.neverType, typed.TypedExprKind.Break)

  def checkContinue(pos: errors.Pos): typed.TypedExpr =
    if loopBreaks.isEmpty then errors.fail(pos, "continue outside a loop")
    typed.TypedExpr(pos, typed.neverType, typed.TypedExprKind.Continue)

  // Calls

  def checkCall(pos: errors.Pos, callee: tree.Expr, arguments: ArrayBuffer[tree.Expr]): typed.TypedExpr =
    callee.kind match
      case tree.ExprKind.Name(name, namePos) => checkNamedCall(pos, callee.pos, namePos, name, arguments)
      case _ => errors.fail(callee.pos, "not a function")

  // calleePos also covers parentheses around the name, and namePos does not.
  def checkNamedCall(
    pos: errors.Pos,
    calleePos: errors.Pos,
    namePos: errors.Pos,
    name: String,
    arguments: ArrayBuffer[tree.Expr]
  ): typed.TypedExpr =
    lookup(calleePos, name) match
      case Binding.Function(index) => checkFunctionCall(pos, name, index, arguments)
      case Binding.BuiltIn => checkBuiltInCall(pos, namePos, name, arguments)
      case Binding.Local(_) => failName(calleePos, "variable cannot be called", name)

  def checkFunctionCall(
    pos: errors.Pos,
    name: String,
    index: Int,
    arguments: ArrayBuffer[tree.Expr]
  ): typed.TypedExpr =
    val signature = signatures(index)
    checkArgumentCount(pos, name, arguments, signature.paramTypes.length)
    val checkedArguments = checkArguments(arguments, signature.paramTypes)
    typed.TypedExpr(pos, signature.returnType, typed.TypedExprKind.Call(index, checkedArguments))

  // Every built-in takes one argument.
  // panic and exit report their panics at the name: pos also covers any parentheses around
  // the call or the name.
  def checkBuiltInCall(
    pos: errors.Pos,
    namePos: errors.Pos,
    name: String,
    arguments: ArrayBuffer[tree.Expr]
  ): typed.TypedExpr =
    checkArgumentCount(pos, name, arguments, 1)
    if name == "panic" then checkPanic(namePos, arguments(0))
    else if name == "exit" then checkExit(namePos, arguments(0))
    else checkPrintInt(pos, arguments(0))

  def checkPrintInt(pos: errors.Pos, argument: tree.Expr): typed.TypedExpr =
    val value = checkExprOfType(argument, typed.intType)
    typed.TypedExpr(pos, typed.unitType, typed.TypedExprKind.PrintInt(value))

  def checkPanic(pos: errors.Pos, argument: tree.Expr): typed.TypedExpr = argument.kind match
    case tree.ExprKind.StringLiteral(message) =>
      typed.TypedExpr(pos, typed.neverType, typed.TypedExprKind.Panic(message))
    case _ => errors.fail(argument.pos, "panic takes a string literal")

  def checkExit(pos: errors.Pos, argument: tree.Expr): typed.TypedExpr =
    val code = checkExprOfType(argument, typed.intType)
    typed.TypedExpr(pos, typed.neverType, typed.TypedExprKind.Exit(code))

  def checkArgumentCount(
    pos: errors.Pos,
    name: String,
    arguments: ArrayBuffer[tree.Expr],
    count: Int
  ): Unit =
    if arguments.length != count then failName(pos, "mismatched argument count", name)

  // Expects as many arguments as paramTypes.
  def checkArguments(
    arguments: ArrayBuffer[tree.Expr],
    paramTypes: ArrayBuffer[Int]
  ): ArrayBuffer[typed.TypedExpr] =
    val checked = ArrayBuffer[typed.TypedExpr]()
    for i <- 0 until arguments.length do
      checked.append(checkExprOfType(arguments(i), paramTypes(i)))
    checked

  def checkReturn(pos: errors.Pos, value: Option[tree.Expr]): typed.TypedExpr =
    val checked = checkExprOfType(returnedExpr(pos, value), returnType)
    typed.TypedExpr(pos, typed.neverType, typed.TypedExprKind.Return(checked))

  def returnedExpr(pos: errors.Pos, value: Option[tree.Expr]): tree.Expr = value match
    case Some(expr) => expr
    case None => tree.Expr(pos, tree.ExprKind.Unit)

  // Names

  // A local hides a function with the same name.
  def lookup(pos: errors.Pos, name: String): Binding =
    val scope = scopeOf(name)
    if scope >= 0 then Binding.Local(scopes(scope)(name))
    else if functionIndexes.contains(name) then Binding.Function(functionIndexes(name))
    else if isBuiltIn(name) then Binding.BuiltIn
    else failName(pos, "undefined name", name)

  // The innermost scope that has the name, or -1.
  def scopeOf(name: String): Int =
    var i = scopes.length - 1
    while i >= 0 && !scopes(i).contains(name) do i -= 1
    i

  def declareLocal(name: String, localType: Int, mutable: Boolean): Int =
    val index = locals.length
    locals.append(typed.LocalVar(localType, mutable))
    scopes(scopes.length - 1)(name) = index
    index

  def openScope(): Unit =
    scopes.append(LinkedHashMap[String, Int]())

  def closeScope(): Unit =
    scopes.remove(scopes.length - 1)

private def missingValue(returnType: Int): String =
  if returnType == typed.neverType then "function must not end"
  else "missing return value"

private def unusedValue(afterNever: Boolean): String =
  if afterNever then "this value is never reached"
  else "unused value, write let _ = to discard it"

private def isBuiltIn(name: String): Boolean =
  name == "print_int" || name == "panic" || name == "exit"

private def isTrueLiteral(expr: tree.Expr): Boolean = expr.kind match
  case tree.ExprKind.BoolLiteral(value) => value
  case _ => false

private def boolValue(pos: errors.Pos, value: Boolean): typed.TypedExpr =
  typed.TypedExpr(pos, typed.boolType, typed.TypedExprKind.BoolLiteral(value))

private def unitValue(pos: errors.Pos): typed.TypedExpr =
  typed.TypedExpr(pos, typed.unitType, typed.TypedExprKind.Unit)

private def expressionStmt(pos: errors.Pos, value: typed.TypedExpr): typed.TypedStmt =
  typed.TypedStmt(pos, typed.TypedStmtKind.Expression(value))

private def fits(actual: Int, expected: Int): Boolean =
  actual == expected || actual == typed.neverType

private def requireType(pos: errors.Pos, actual: Int, expected: Int): Unit =
  if !fits(actual, expected) then errors.fail(pos, mismatch(expected, actual))

private def mismatch(expected: Int, actual: Int): String =
  val message = StringBuilder("mismatched type: expected ")
  message.append(typed.typeName(expected))
  message.append(", got ")
  message.append(typed.typeName(actual))
  message.toString

// Joins strings here only, because tre has no + on str.
private def failName(pos: errors.Pos, message: String, name: String): Nothing =
  errors.fail(pos, message + ": " + name)

// The type of a parameter or variable, which holds a value, so it cannot be never.
private def valueTypeId(typeName: tree.TypeName): Int =
  val id = typeId(typeName)
  if id == typed.neverType then errors.fail(typeName.pos, "only a return type can be never")
  id

private def typeId(typeName: tree.TypeName): Int = typeName.name match
  case "int" => typed.intType
  case "unit" => typed.unitType
  case "bool" => typed.boolType
  case "never" => typed.neverType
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
