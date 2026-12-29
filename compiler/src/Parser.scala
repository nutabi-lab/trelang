import scala.collection.mutable.ArrayBuffer

// How tightly an infix operator binds; 0 means the token is not one.
def power(kind: TokenKind): Int = kind match
  case TokenKind.Plus => 1
  case _ => 0

class Parser(tokens: ArrayBuffer[Token]):
  var idx = 0
  // Whether a newline ends an expression. Off directly inside parentheses.
  var newlineEnds = true

  // Reading tokens

  def current(): Token = tokens(idx)
  def at(kind: TokenKind): Boolean = current().kind == kind
  def newlineStops(): Boolean = newlineEnds && current().newlineBefore
  def failHere(message: String): Nothing = fail(current().position, message)

  def advance(): Token =
    val token = current()
    idx += 1
    token

  def expect(kind: TokenKind, message: String): Token =
    if !at(kind) then failHere(message)
    advance()

  def expectSameLine(message: String): Unit =
    if current().newlineBefore then failHere(message)

  def expectStatementEnd(): Unit =
    if !at(TokenKind.Semicolon) && !at(TokenKind.RightBrace) && !current().newlineBefore then
      failHere("expected ;, }, or newline")

  def skipSemicolons(): Unit =
    while at(TokenKind.Semicolon) do advance()

  // Returns the old newlineEnds, for closeParen to restore.
  def openParen(): Boolean =
    expect(TokenKind.LeftParen, "expected (")
    val saved = newlineEnds
    newlineEnds = false
    saved

  def closeParen(saved: Boolean, message: String): Unit =
    expect(TokenKind.RightParen, message)
    newlineEnds = saved

  // Functions

  def parseProgram(): Program =
    val functions = ArrayBuffer[FunctionDecl]()
    while !at(TokenKind.Eof) do functions.append(parseFunction())
    Program(functions)

  def parseFunction(): FunctionDecl =
    expect(TokenKind.Fn, "expected fn")
    val name = expect(TokenKind.Name, "expected function name")
    val parameters = parseParameters()
    expect(TokenKind.Arrow, "expected ->")
    val returnType = parseTypeName()
    if at(TokenKind.LeftBrace) then expectSameLine("{ must be on the same line as function declaration")
    val body = parseBody()
    FunctionDecl(name.position, name.text, parameters, returnType, body)

  def parseParameters(): ArrayBuffer[Parameter] =
    val parameters = ArrayBuffer[Parameter]()
    expect(TokenKind.LeftParen, "expected (")
    if !at(TokenKind.RightParen) then
      parameters.append(parseParameter())
      while at(TokenKind.Comma) do
        advance()
        parameters.append(parseParameter())
    expect(TokenKind.RightParen, "expected , or )")
    parameters

  def parseParameter(): Parameter =
    val name = expect(TokenKind.Name, "expected parameter name")
    expect(TokenKind.Colon, "expected :")
    Parameter(name.position, name.text, parseTypeName())

  def parseTypeName(): TypeName =
    val name = expect(TokenKind.Name, "expected type name")
    TypeName(name.position, name.text)

  // Statements

  def parseBody(): ArrayBuffer[Stmt] =
    val body = ArrayBuffer[Stmt]()
    expect(TokenKind.LeftBrace, "expected {")
    skipSemicolons()
    while !at(TokenKind.RightBrace) do
      body.append(parseStmt())
      expectStatementEnd()
      skipSemicolons()
    expect(TokenKind.RightBrace, "expected }")
    body

  def parseStmt(): Stmt =
    val keyword = expect(TokenKind.Return, "expected return or }")
    expectSameLine("return value must be on the same line as return")
    Stmt(keyword.position, StmtKind.Return(parseExpr(0)))

  // Expressions

  // Takes only operators that bind tighter than minPower.
  def parseExpr(minPower: Int): Expr =
    var left = parsePostfix()
    while power(current().kind) > minPower && !newlineStops() do
      val op = advance()
      val right = parseExpr(power(op.kind))
      left = Expr(op.position, ExprKind.Add(left, right))
    left

  def parsePostfix(): Expr =
    var expr = parsePrimary()
    while at(TokenKind.LeftParen) && !newlineStops() do
      expr = Expr(expr.pos, ExprKind.Call(expr, parseArguments()))
    expr

  def parseArguments(): ArrayBuffer[Expr] =
    val arguments = ArrayBuffer[Expr]()
    val saved = openParen()
    if !at(TokenKind.RightParen) then
      arguments.append(parseExpr(0))
      while at(TokenKind.Comma) do
        advance()
        arguments.append(parseExpr(0))
    closeParen(saved, "expected , or )")
    arguments

  def parsePrimary(): Expr =
    current().kind match
      case TokenKind.Int => parseIntLiteral()
      case TokenKind.Name => parseName()
      case TokenKind.LeftParen => parseGrouped()
      case _ => failHere("expected an expression")

  def parseIntLiteral(): Expr =
    val token = advance()
    Expr(token.position, ExprKind.IntLiteral(token.text))

  def parseName(): Expr =
    val token = advance()
    Expr(token.position, ExprKind.Name(token.text))

  def parseGrouped(): Expr =
    val saved = openParen()
    val inner = parseExpr(0)
    closeParen(saved, "expected )")
    inner

// Turns the tokens of one file, which end with Eof, into its syntax tree.
def parse(tokens: ArrayBuffer[Token]): Program =
  Parser(tokens).parseProgram()
