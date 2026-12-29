package lower

import scala.collection.mutable.ArrayBuffer

// Turns the typed tree into the intermediate representation.
// Functions keep their order, so the indexes in calls stay valid.
def lower(program: typed.TypedProgram): ir.Program =
  val functions = ArrayBuffer[ir.Function]()
  for function <- program.functions do functions.append(Lowerer(function).lowerFunction())
  ir.Program(functions)

// Lowers one function, so temporaries are numbered from 0 in each.
private class Lowerer(function: typed.TypedFunction):
  // The label and instructions of the current block. The entry is block 0.
  var currentLabel = 0
  var instructions = ArrayBuffer[ir.Instruction]()
  // The finished blocks.
  val blocks = ArrayBuffer[ir.Block]()
  // False after a terminator, where the code can never run.
  var inBlock = true
  // Indexed by label: whether a jump that can run goes there.
  val usedLabels = ArrayBuffer[Boolean](true)
  // Indexed by temporary.
  val tempTypes = ArrayBuffer[Int]()

  def lowerFunction(): ir.Function =
    // All locals come first, so local i is temporary i.
    for local <- function.locals do newTemp(local.typeId)
    val result = lowerExpr(function.body)
    terminate(ir.Terminator.Return(result))
    ir.Function(
      function.name,
      function.paramCount,
      tempTypes,
      function.returnType,
      blocks
    )

  // Returns the temporary that holds the value.
  // Operands and arguments are lowered left to right, which fixes the order they run in.
  def lowerExpr(expr: typed.TypedExpr): Int = expr.kind match
    case typed.TypedExprKind.IntLiteral(value) => lowerConst(expr.pos, expr.typeId, value)
    case typed.TypedExprKind.Unit => lowerUnit(expr.pos)
    case typed.TypedExprKind.BoolLiteral(value) =>
      lowerConst(expr.pos, expr.typeId, if value then 1L else 0L)
    case typed.TypedExprKind.Local(index) => lowerRead(expr.pos, index)
    case typed.TypedExprKind.Not(operand) => lowerNot(expr.pos, expr.typeId, operand)
    case typed.TypedExprKind.Binary(op, left, right) =>
      val loweredLeft = lowerExpr(left)
      val loweredRight = lowerExpr(right)
      lowerBinary(expr.pos, expr.typeId, op, loweredLeft, loweredRight)
    case typed.TypedExprKind.And(left, right) => lowerShortCircuit(expr.pos, left, right, true)
    case typed.TypedExprKind.Or(left, right) => lowerShortCircuit(expr.pos, left, right, false)
    case typed.TypedExprKind.Call(callee, arguments) =>
      val temps = ArrayBuffer[Int]()
      for argument <- arguments do temps.append(lowerExpr(argument))
      val target = newTemp(expr.typeId)
      emit(expr.pos, ir.InstructionKind.Call(target, callee, temps))
      target
    case typed.TypedExprKind.PrintInt(value) =>
      val printed = lowerExpr(value)
      emit(expr.pos, ir.InstructionKind.PrintInt(printed))
      lowerUnit(expr.pos)
    case typed.TypedExprKind.Block(statements, value) =>
      for statement <- statements do lowerStmt(statement)
      lowerExpr(value)
    case typed.TypedExprKind.If(condition, body, otherwise) =>
      lowerIf(expr.pos, expr.typeId, condition, body, otherwise)
    case typed.TypedExprKind.Return(value) =>
      val returned = lowerExpr(value)
      terminate(ir.Terminator.Return(returned))
      // Nothing live reads it.
      returned
    case _ => errors.fail(expr.pos, "not supported yet")

  def lowerNot(pos: errors.Pos, typeId: Int, operand: typed.TypedExpr): Int =
    val source = lowerExpr(operand)
    val target = newTemp(typeId)
    emit(pos, ir.InstructionKind.Not(target, source))
    target

  def lowerIf(
    pos: errors.Pos,
    typeId: Int,
    condition: typed.TypedExpr,
    body: typed.TypedExpr,
    otherwise: typed.TypedExpr
  ): Int =
    val tested = lowerExpr(condition)
    val result = newTemp(typeId)
    val bodyLabel = newLabel()
    val elseLabel = newLabel()
    val endLabel = newLabel()
    branch(tested, bodyLabel, elseLabel)
    startBlock(bodyLabel)
    lowerArm(pos, body, result, endLabel)
    startBlock(elseLabel)
    lowerArm(pos, otherwise, result, endLabel)
    startBlock(endLabel)
    result

  // && runs its right side if the left one is true, and || if it is false.
  def lowerShortCircuit(
    pos: errors.Pos,
    left: typed.TypedExpr,
    right: typed.TypedExpr,
    isAnd: Boolean
  ): Int =
    val first = lowerExpr(left)
    val result = newTemp(typed.boolType)
    val rightLabel = newLabel()
    val endLabel = newLabel()
    emit(pos, ir.InstructionKind.Copy(result, first))
    if isAnd then branch(first, rightLabel, endLabel)
    else branch(first, endLabel, rightLabel)
    startBlock(rightLabel)
    lowerArm(pos, right, result, endLabel)
    startBlock(endLabel)
    result

  // One way through an if, && or ||: it leaves its value in result.
  def lowerArm(pos: errors.Pos, value: typed.TypedExpr, result: Int, endLabel: Int): Unit =
    val source = lowerExpr(value)
    emit(pos, ir.InstructionKind.Copy(result, source))
    jump(endLabel)

  def lowerStmt(stmt: typed.TypedStmt): Unit = stmt.kind match
    case typed.TypedStmtKind.Assign(local, op, value) => lowerAssign(stmt.pos, local, op, value)
    case typed.TypedStmtKind.Expression(value) => lowerExpr(value)

  def lowerAssign(
    pos: errors.Pos,
    local: Int,
    op: Option[ops.BinaryOp],
    value: typed.TypedExpr
  ): Unit = op match
    case Some(binaryOp) => lowerCompoundAssign(pos, local, binaryOp, value)
    case None =>
      val source = lowerExpr(value)
      emit(pos, ir.InstructionKind.Copy(local, source))

  // The local is read before the value runs, which may change it.
  def lowerCompoundAssign(pos: errors.Pos, local: Int, op: ops.BinaryOp, value: typed.TypedExpr): Unit =
    val old = lowerCopy(pos, local)
    val operand = lowerExpr(value)
    val result = lowerBinary(pos, tempTypes(local), op, old, operand)
    emit(pos, ir.InstructionKind.Copy(local, result))

  // A var may change later, so its value is copied where it is read.
  def lowerRead(pos: errors.Pos, local: Int): Int =
    if function.locals(local).mutable then lowerCopy(pos, local)
    else local

  def lowerCopy(pos: errors.Pos, source: Int): Int =
    val target = newTemp(tempTypes(source))
    emit(pos, ir.InstructionKind.Copy(target, source))
    target

  def lowerBinary(pos: errors.Pos, typeId: Int, op: ops.BinaryOp, left: Int, right: Int): Int =
    val target = newTemp(typeId)
    emit(pos, ir.InstructionKind.Binary(target, op, left, right))
    target

  def lowerUnit(pos: errors.Pos): Int = lowerConst(pos, typed.unitType, 0)

  def lowerConst(pos: errors.Pos, typeId: Int, value: Long): Int =
    val target = newTemp(typeId)
    emit(pos, ir.InstructionKind.IntConst(target, value))
    target

  // Makes a temporary and returns its number.
  def newTemp(typeId: Int): Int =
    val temp = tempTypes.length
    tempTypes.append(typeId)
    temp

  def newLabel(): Int =
    val label = usedLabels.length
    usedLabels.append(false)
    label

  def emit(pos: errors.Pos, kind: ir.InstructionKind): Unit =
    if inBlock then instructions.append(ir.Instruction(pos, kind))

  def jump(label: Int): Unit =
    useLabel(label)
    terminate(ir.Terminator.Jump(label))

  def branch(condition: Int, thenLabel: Int, elseLabel: Int): Unit =
    useLabel(thenLabel)
    useLabel(elseLabel)
    terminate(ir.Terminator.Branch(condition, thenLabel, elseLabel))

  // A jump that can never run does not count.
  def useLabel(label: Int): Unit =
    if inBlock then usedLabels(label) = true

  // The code stays dead if nothing jumps to the label.
  def startBlock(label: Int): Unit =
    currentLabel = label
    instructions = ArrayBuffer[ir.Instruction]()
    inBlock = usedLabels(label)

  // Closes the current block, if inside one.
  def terminate(terminator: ir.Terminator): Unit =
    if inBlock then blocks.append(ir.Block(currentLabel, instructions, terminator))
    inBlock = false
