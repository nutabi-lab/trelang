import scala.collection.mutable.{ArrayBuffer, LinkedHashMap}

// params maps each parameter's name to its index in paramTypes.
case class Signature(
  params: LinkedHashMap[String, Int],
  paramTypes: ArrayBuffer[Int],
  returnType: Int
)

// What a name refers to.
enum Binding:
  case Local(index: Int)
  case Function(index: Int)

// Joins strings here only, because tre has no + on str.
def failName(pos: Pos, message: String, name: String): Nothing =
  fail(pos, message + ": " + name)

def typeId(typeName: TypeName): Int = typeName.name match
  case "int" => intType
  case _ => failName(typeName.pos, "undefined type", typeName.name)

def parseInt(pos: Pos, text: String): Long =
  var value = 0L
  for char <- text do
    val digit = char - '0'
    // Checked before the multiplication, which could overflow.
    if value > (Long.MaxValue - digit) / 10 then failName(pos, "number too large", text)
    value = value * 10 + digit
  value

class Checker(program: Program, file: Int):
  val functionIndexes = LinkedHashMap[String, Int]()
  val signatures = ArrayBuffer[Signature]()
  // The locals of the function being checked.
  var locals = LinkedHashMap[String, Int]()
  var localTypes = ArrayBuffer[Int]()

  // Functions may be used before they are declared, so all signatures come first.
  def checkProgram(): TypedProgram =
    collectSignatures()
    checkMain()
    checkFunctions()

  // Signatures

  def collectSignatures(): Unit =
    for function <- program.functions do
      declareFunction(function)
      signatures.append(signatureOf(function))

  def declareFunction(function: FunctionDecl): Unit =
    if functionIndexes.contains(function.name) then
      failName(function.pos, "duplicate function", function.name)
    functionIndexes(function.name) = functionIndexes.size

  def signatureOf(function: FunctionDecl): Signature =
    val params = LinkedHashMap[String, Int]()
    val paramTypes = ArrayBuffer[Int]()
    for param <- function.parameters do
      declareParameter(params, param)
      paramTypes.append(typeId(param.paramType))
    Signature(params, paramTypes, typeId(function.returnType))

  def declareParameter(params: LinkedHashMap[String, Int], param: Parameter): Unit =
    if params.contains(param.name) then
      failName(param.pos, "duplicate parameter", param.name)
    params(param.name) = params.size

  // main(args: []str) must wait until there are slices.
  def checkMain(): Unit =
    if !functionIndexes.contains("main") then
      fail(Pos(file, 1, 1), "missing function main")
    val index = functionIndexes("main")
    if !signatures(index).params.isEmpty then
      fail(program.functions(index).pos, "main cannot have parameters")

  // Functions

  def checkFunctions(): TypedProgram =
    val functions = ArrayBuffer[TypedFunction]()
    for index <- 0 until program.functions.length do functions.append(checkFunction(index))
    TypedProgram(functions)

  def checkFunction(index: Int): TypedFunction =
    val function = program.functions(index)
    val signature = signatures(index)
    enterFunction(signature)
    val body = checkBody(function.body, signature.returnType)
    checkReturns(function)
    TypedFunction(function.name, signature.paramTypes, signature.returnType, body)

  // Shares the signature's own collections, so nothing may be added to them.
  def enterFunction(signature: Signature): Unit =
    locals = signature.params
    localTypes = signature.paramTypes

  // return is the only statement so far, so only an empty body lacks one.
  def checkReturns(function: FunctionDecl): Unit =
    if function.body.isEmpty then
      failName(function.pos, "missing return statement", function.name)

  // Statements

  def checkBody(body: ArrayBuffer[Stmt], returnType: Int): ArrayBuffer[TypedStmt] =
    val checked = ArrayBuffer[TypedStmt]()
    for stmt <- body do checked.append(checkStmt(stmt, returnType))
    checked

  def checkStmt(stmt: Stmt, returnType: Int): TypedStmt = stmt.kind match
    case StmtKind.Return(value) =>
      TypedStmt(stmt.pos, TypedStmtKind.Return(checkExprOfType(value, returnType)))

  // Expressions

  def checkExpr(expr: Expr): TypedExpr = expr.kind match
    case ExprKind.IntLiteral(text) => checkIntLiteral(expr.pos, text)
    case ExprKind.Name(name) => checkName(expr.pos, name)
    case ExprKind.Add(left, right) => checkAdd(expr.pos, left, right)
    case ExprKind.Call(callee, arguments) => checkCall(expr.pos, callee, arguments)

  // Cannot fail while int is the only type.
  def checkExprOfType(expr: Expr, expected: Int): TypedExpr =
    val checked = checkExpr(expr)
    if checked.typeId != expected then fail(expr.pos, "mismatched type")
    checked

  def checkIntLiteral(pos: Pos, text: String): TypedExpr =
    TypedExpr(pos, intType, TypedExprKind.IntLiteral(parseInt(pos, text)))

  def checkName(pos: Pos, name: String): TypedExpr = lookup(pos, name) match
    case Binding.Local(index) => TypedExpr(pos, localTypes(index), TypedExprKind.Local(index))
    case Binding.Function(_) => failName(pos, "function is not a value", name)

  def checkAdd(pos: Pos, left: Expr, right: Expr): TypedExpr =
    val checkedLeft = checkExprOfType(left, intType)
    val checkedRight = checkExprOfType(right, intType)
    TypedExpr(pos, intType, TypedExprKind.Add(checkedLeft, checkedRight))

  def checkCall(pos: Pos, callee: Expr, arguments: ArrayBuffer[Expr]): TypedExpr =
    val name = calleeName(callee)
    val index = calleeIndex(callee.pos, name)
    val signature = signatures(index)
    checkArgumentCount(pos, name, arguments, signature)
    val checkedArguments = checkArguments(arguments, signature.paramTypes)
    TypedExpr(pos, signature.returnType, TypedExprKind.Call(index, checkedArguments))

  def calleeName(callee: Expr): String = callee.kind match
    case ExprKind.Name(name) => name
    case _ => fail(callee.pos, "not a function")

  def calleeIndex(pos: Pos, name: String): Int = lookup(pos, name) match
    case Binding.Function(index) => index
    case Binding.Local(_) => failName(pos, "parameter cannot be called", name)

  def checkArgumentCount(
    pos: Pos,
    name: String,
    arguments: ArrayBuffer[Expr],
    signature: Signature
  ): Unit =
    if arguments.length != signature.paramTypes.length then
      failName(pos, "mismatched argument count", name)

  // Expects as many arguments as paramTypes.
  def checkArguments(
    arguments: ArrayBuffer[Expr],
    paramTypes: ArrayBuffer[Int]
  ): ArrayBuffer[TypedExpr] =
    val checked = ArrayBuffer[TypedExpr]()
    for i <- 0 until arguments.length do
      checked.append(checkExprOfType(arguments(i), paramTypes(i)))
    checked

  // Names

  // A local hides a function with the same name.
  def lookup(pos: Pos, name: String): Binding =
    if locals.contains(name) then Binding.Local(locals(name))
    else if functionIndexes.contains(name) then Binding.Function(functionIndexes(name))
    else failName(pos, "undefined name", name)

// Checks names, types and argument counts, and builds the typed tree.
// file is only for the error about a missing main, which has no better position.
def check(program: Program, file: Int): TypedProgram =
  Checker(program, file).checkProgram()
