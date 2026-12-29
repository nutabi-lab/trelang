package parser

import scala.collection.mutable.ArrayBuffer

// Turns the tokens of one file, which end with Eof, into its syntax tree.
def parse(tokens: ArrayBuffer[lexer.Token]): tree.Program =
  Parser(tokens).parseProgram()

private class Parser(tokens: ArrayBuffer[lexer.Token]):
  var idx = 0
  // Whether a newline ends an expression. Off directly inside parentheses.
  var newlineEnds = true

  // Functions

  def parseProgram(): tree.Program =
    val functions = ArrayBuffer[tree.FunctionDecl]()
    while !at(lexer.TokenKind.Eof) do functions.append(parseFunction())
    tree.Program(functions)

  def parseFunction(): tree.FunctionDecl =
    expect(lexer.TokenKind.Fn, "expected fn")
    val name = expect(lexer.TokenKind.Name, "expected function name")
    val parameters = parseParameters()
    val returnType =
      if at(lexer.TokenKind.Arrow) then
        advance()
        Some(parseTypeName())
      else if at(lexer.TokenKind.LeftBrace) then
        None
      else failHere("expected -> or {")
    if at(lexer.TokenKind.LeftBrace) then expectSameLine("{ must be on the same line as function declaration")
    val body = parseBlock()
    tree.FunctionDecl(name.position, name.text, parameters, returnType, body)

  def parseParameters(): ArrayBuffer[tree.Parameter] =
    val parameters = ArrayBuffer[tree.Parameter]()
    expect(lexer.TokenKind.LeftParen, "expected (")
    if !at(lexer.TokenKind.RightParen) then
      parameters.append(parseParameter())
      while at(lexer.TokenKind.Comma) do
        advance()
        parameters.append(parseParameter())
    expect(lexer.TokenKind.RightParen, "expected , or )")
    parameters

  def parseParameter(): tree.Parameter =
    val name = expect(lexer.TokenKind.Name, "expected parameter name")
    expect(lexer.TokenKind.Colon, "expected :")
    tree.Parameter(name.position, name.text, parseTypeName())

  def parseTypeName(): tree.TypeName =
    val name = expect(lexer.TokenKind.Name, "expected type name")
    tree.TypeName(name.position, name.text)

  // Statements

  def parseBlock(): tree.Block =
    val statements = ArrayBuffer[tree.Stmt]()
    val brace = expect(lexer.TokenKind.LeftBrace, "expected {")
    val saved = newlineEnds
    newlineEnds = true
    skipSemicolons()
    while !at(lexer.TokenKind.RightBrace) && !at(lexer.TokenKind.Eof) do
      statements.append(parseStmt())
      expectStatementEnd()
      skipSemicolons()
    expect(lexer.TokenKind.RightBrace, "expected a statement or }")
    newlineEnds = saved
    tree.Block(brace.position, statements)

  def parseStmt(): tree.Stmt = current().kind match
    case lexer.TokenKind.Let | lexer.TokenKind.Var => parseDeclare()
    case lexer.TokenKind.Minus =>
      expectNoSpaceAfterMinus()
      parseExprStmt()
    case _ => parseExprStmt()

  def parseDeclare(): tree.Stmt =
    val keyword = advance()
    val mutable = keyword.kind == lexer.TokenKind.Var
    val varName =
      if !mutable && at(lexer.TokenKind.Underscore) then advance()
      else expect(lexer.TokenKind.Name, "expected variable name")
    val varType =
      if at(lexer.TokenKind.Colon) then
        advance()
        val varTypeName = parseTypeName()
        expect(lexer.TokenKind.Equal, "expected =")
        Some(varTypeName)
      else
        expect(lexer.TokenKind.Equal, "expected : or =")
        None
    val kind = tree.StmtKind.Declare(mutable, varName.text, varType, parseExpr(0))
    tree.Stmt(keyword.position, kind)

  def parseExprStmt(): tree.Stmt =
    val expr = parseExpr(0)
    if isAssignment(current().kind) && !current().newlineBefore then parseAssign(expr)
    else tree.Stmt(expr.pos, tree.StmtKind.Expression(expr))

  def parseAssign(target: tree.Expr): tree.Stmt =
    val token = advance()
    val value = parseExpr(0)
    tree.Stmt(token.position, tree.StmtKind.Assign(target, assignmentOp(token.kind), value))

  // Expressions

  // Takes only operators that bind tighter than minPower.
  def parseExpr(minPower: Int): tree.Expr =
    var left = parsePrefix()
    while power(current().kind) > minPower && !newlineStops() do
      val op = advance()
      val right = parseExpr(power(op.kind))
      left = tree.Expr(op.position, tree.ExprKind.Binary(parseBinaryOp(op.kind), left, right))
    left

  def parsePrefix(): tree.Expr =
    current().kind match
      case lexer.TokenKind.Minus => parseMinus()
      case lexer.TokenKind.Return => parseReturn()
      case _ => parsePostfix()

  // A - directly before a number is part of the literal.
  def parseMinus(): tree.Expr =
    val minus = advance()
    val kind =
      if at(lexer.TokenKind.Int) then tree.ExprKind.IntLiteral(minus.text + advance().text)
      else tree.ExprKind.Negate(parsePrefix())
    tree.Expr(minus.position, kind)

  def parseReturn(): tree.Expr =
    val keyword = advance()
    val value = if returnEnds() then None else Some(parseExpr(0))
    tree.Expr(keyword.position, tree.ExprKind.Return(value))

  def parsePostfix(): tree.Expr =
    var expr = parsePrimary()
    while at(lexer.TokenKind.LeftParen) && !newlineStops() do
      expr = tree.Expr(expr.pos, tree.ExprKind.Call(expr, parseArguments()))
    expr

  def parseArguments(): ArrayBuffer[tree.Expr] =
    val arguments = ArrayBuffer[tree.Expr]()
    val saved = openParen()
    if !at(lexer.TokenKind.RightParen) then
      arguments.append(parseExpr(0))
      while at(lexer.TokenKind.Comma) do
        advance()
        arguments.append(parseExpr(0))
    closeParen(saved, "expected , or )")
    arguments

  def parsePrimary(): tree.Expr =
    current().kind match
      case lexer.TokenKind.Int => parseIntLiteral()
      case lexer.TokenKind.Name => parseName()
      case lexer.TokenKind.LeftParen => parseGrouped()
      case lexer.TokenKind.LeftBrace => parseNestedBlock()
      case _ => failHere("expected an expression")

  def parseIntLiteral(): tree.Expr =
    val token = advance()
    tree.Expr(token.position, tree.ExprKind.IntLiteral(token.text))

  def parseName(): tree.Expr =
    val token = advance()
    tree.Expr(token.position, tree.ExprKind.Name(token.text))

  def parseGrouped(): tree.Expr =
    val pos = current().position
    val saved = openParen()
    if at(lexer.TokenKind.RightParen) then
      closeParen(saved, "expected )")
      tree.Expr(pos, tree.ExprKind.Unit)
    else
      val inner = parseExpr(0)
      closeParen(saved, "expected )")
      inner

  def parseNestedBlock(): tree.Expr =
    val block = parseBlock()
    tree.Expr(block.pos, tree.ExprKind.Nested(block))

  def parseBinaryOp(kind: lexer.TokenKind): ops.BinaryOp = kind match
    case lexer.TokenKind.Plus => ops.BinaryOp.Add
    case lexer.TokenKind.Minus => ops.BinaryOp.Sub
    case lexer.TokenKind.Star => ops.BinaryOp.Mul
    case lexer.TokenKind.Slash => ops.BinaryOp.Div
    case lexer.TokenKind.Percent => ops.BinaryOp.Rem
    case lexer.TokenKind.LeftShift => ops.BinaryOp.ShiftLeft
    case lexer.TokenKind.RightShift => ops.BinaryOp.ShiftRight
    case lexer.TokenKind.Ampersand => ops.BinaryOp.BitAnd
    case lexer.TokenKind.Pipe => ops.BinaryOp.BitOr
    case lexer.TokenKind.Caret => ops.BinaryOp.BitXor
    case _ => failHere("expected an operator")

  // Reading tokens

  def expectStatementEnd(): Unit =
    if !at(lexer.TokenKind.Semicolon) && !at(lexer.TokenKind.RightBrace) && !current().newlineBefore then
      failHere("expected ;, }, or newline")

  // Otherwise the line would look like the rest of the one before it.
  def expectNoSpaceAfterMinus(): Unit =
    val minus = current().position
    val next = tokens(idx + 1).position
    if next.line != minus.line || next.column != minus.column + 1 then
      failHere("a statement cannot start with - and a space")

  // Whether a return has no value.
  def returnEnds(): Boolean =
    current().newlineBefore ||
    at(lexer.TokenKind.RightBrace) ||
    at(lexer.TokenKind.RightParen) ||
    at(lexer.TokenKind.Comma) ||
    at(lexer.TokenKind.Semicolon) ||
    at(lexer.TokenKind.Eof)

  def skipSemicolons(): Unit =
    while at(lexer.TokenKind.Semicolon) do advance()

  // Returns the old newlineEnds, for closeParen to restore.
  def openParen(): Boolean =
    expect(lexer.TokenKind.LeftParen, "expected (")
    val saved = newlineEnds
    newlineEnds = false
    saved

  def closeParen(saved: Boolean, message: String): Unit =
    expect(lexer.TokenKind.RightParen, message)
    newlineEnds = saved

  def expectSameLine(message: String): Unit =
    if current().newlineBefore then failHere(message)

  def expect(kind: lexer.TokenKind, message: String): lexer.Token =
    if !at(kind) then failHere(message)
    advance()

  def advance(): lexer.Token =
    val token = current()
    idx += 1
    token

  def current(): lexer.Token = tokens(idx)
  def at(kind: lexer.TokenKind): Boolean = current().kind == kind
  def newlineStops(): Boolean = newlineEnds && current().newlineBefore
  def failHere(message: String): Nothing = errors.fail(current().position, message)

// How tightly an infix operator binds; 0 means the token is not one.
private def power(kind: lexer.TokenKind): Int = kind match
  case lexer.TokenKind.Pipe => 4
  case lexer.TokenKind.Caret => 5
  case lexer.TokenKind.Ampersand => 6
  case lexer.TokenKind.LeftShift | lexer.TokenKind.RightShift => 7
  case lexer.TokenKind.Plus | lexer.TokenKind.Minus => 8
  case lexer.TokenKind.Star | lexer.TokenKind.Slash | lexer.TokenKind.Percent => 9
  case _ => 0

private def isAssignment(kind: lexer.TokenKind): Boolean =
  kind == lexer.TokenKind.Equal || !assignmentOp(kind).isEmpty

// The + of a +=. None for a plain =, and for any other token.
private def assignmentOp(kind: lexer.TokenKind): Option[ops.BinaryOp] = kind match
  case lexer.TokenKind.PlusEqual => Some(ops.BinaryOp.Add)
  case lexer.TokenKind.MinusEqual => Some(ops.BinaryOp.Sub)
  case lexer.TokenKind.StarEqual => Some(ops.BinaryOp.Mul)
  case lexer.TokenKind.SlashEqual => Some(ops.BinaryOp.Div)
  case lexer.TokenKind.PercentEqual => Some(ops.BinaryOp.Rem)
  case lexer.TokenKind.LeftShiftEqual => Some(ops.BinaryOp.ShiftLeft)
  case lexer.TokenKind.RightShiftEqual => Some(ops.BinaryOp.ShiftRight)
  case lexer.TokenKind.AmpersandEqual => Some(ops.BinaryOp.BitAnd)
  case lexer.TokenKind.CaretEqual => Some(ops.BinaryOp.BitXor)
  case lexer.TokenKind.PipeEqual => Some(ops.BinaryOp.BitOr)
  case _ => None
