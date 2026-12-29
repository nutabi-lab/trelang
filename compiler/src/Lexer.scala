package lexer

import scala.collection.mutable.ArrayBuffer

enum TokenKind:
  case Eof
  case Fn, Return, Let, Var
  case If, Else, True, False
  case LeftParen, RightParen
  case LeftBrace, RightBrace
  case Comma, Colon, Semicolon, Arrow
  case Plus, Minus, Star, Slash, Percent
  case LeftShift, RightShift
  case Ampersand, Caret, Pipe
  case EqualEqual, BangEqual
  case Less, LessEqual, Greater, GreaterEqual
  case Bang, AmpersandAmpersand, PipePipe
  case Equal
  case PlusEqual, MinusEqual, StarEqual, SlashEqual, PercentEqual
  case LeftShiftEqual, RightShiftEqual
  case AmpersandEqual, CaretEqual, PipeEqual
  case Underscore
  case Name
  case Int

case class Token(
  kind: TokenKind,
  position: errors.Pos,
  text: String,
  newlineBefore: Boolean
)

def lex(source: String, file: Int): ArrayBuffer[Token] =
  Lexer(source, file).run()

private class Lexer(source: String, file: Int):
  var idx = 0
  var line = 1
  var lineStart = 0
  var newlineSeen = false

  val tokens = ArrayBuffer[Token]()
  val sourceLength = source.length()

  def run(): ArrayBuffer[Token] =
    while !atEnd() do consumeOne()
    addToken(TokenKind.Eof, idx, position())
    tokens

  def consumeOne(): Unit =
    val c = current()
    if c == '\n' then newline()
    else if isWhitespace(c) then skipWhitespace()
    else if startsComment(c, peek()) then skipComment()
    else if isDigit(c) then readNumber()
    else if isLetter(c) then readWord()
    else readSymbol()

  def newline(): Unit =
    line += 1
    newlineSeen = true
    idx += 1
    lineStart = idx

  def skipWhitespace(): Unit =
    while !atEnd() && isWhitespace(current()) do idx += 1

  def skipComment(): Unit =
    while !atEnd() && current() != '\n' do idx += 1

  def readNumber(): Unit =
    val start = idx
    val pos = position()
    while !atEnd() && isDigit(current()) do idx += 1
    addToken(TokenKind.Int, start, pos)

  def readWord(): Unit =
    val start = idx
    val pos = position()
    while !atEnd() && (isDigit(current()) || isLetter(current())) do idx += 1
    val kind = source.substring(start, idx) match
      case "fn" => TokenKind.Fn
      case "return" => TokenKind.Return
      case "let" => TokenKind.Let
      case "var" => TokenKind.Var
      case "_" => TokenKind.Underscore
      case _ => TokenKind.Name
    addToken(kind, start, pos)

  def readSymbol(): Unit =
    val start = idx
    val pos = position()
    val c = current()
    idx += 1
    val kind = c match
      case '=' => TokenKind.Equal
      case '+' => withEqual(TokenKind.Plus, TokenKind.PlusEqual)
      case '-' =>
        if at('>') then
          idx += 1
          TokenKind.Arrow
        else withEqual(TokenKind.Minus, TokenKind.MinusEqual)
      case '*' => withEqual(TokenKind.Star, TokenKind.StarEqual)
      case '/' => withEqual(TokenKind.Slash, TokenKind.SlashEqual)
      case '%' => withEqual(TokenKind.Percent, TokenKind.PercentEqual)
      case '<' =>
        if !at('<') then errors.fail(pos, "expected < after <")
        idx += 1
        withEqual(TokenKind.LeftShift, TokenKind.LeftShiftEqual)
      case '>' =>
        if !at('>') then errors.fail(pos, "expected > after >")
        idx += 1
        withEqual(TokenKind.RightShift, TokenKind.RightShiftEqual)
      case '&' => withEqual(TokenKind.Ampersand, TokenKind.AmpersandEqual)
      case '^' => withEqual(TokenKind.Caret, TokenKind.CaretEqual)
      case '|' => withEqual(TokenKind.Pipe, TokenKind.PipeEqual)
      case '(' => TokenKind.LeftParen
      case ')' => TokenKind.RightParen
      case '{' => TokenKind.LeftBrace
      case '}' => TokenKind.RightBrace
      case ',' => TokenKind.Comma
      case ':' => TokenKind.Colon
      case ';' => TokenKind.Semicolon
      case _ => errors.fail(pos, unexpected(c))
    addToken(kind, start, pos)

  // Picks the kind of an operator that may have an = directly after it, and takes the =.
  def withEqual(plain: TokenKind, assigning: TokenKind): TokenKind =
    if at('=') then
      idx += 1
      assigning
    else plain

  def addToken(kind: TokenKind, start: Int, pos: errors.Pos): Unit =
    val text = source.substring(start, idx)
    tokens.append(Token(kind, pos, text, newlineSeen))
    newlineSeen = false

  def atEnd(): Boolean = idx >= sourceLength
  def at(c: Char): Boolean = !atEnd() && current() == c
  def current(): Char = source.charAt(idx)
  def peek(): Char = if idx + 1 < sourceLength then source.charAt(idx + 1) else '\u0000'
  def position(): errors.Pos = errors.Pos(file, line, idx - lineStart + 1)

private def isWhitespace(c: Char): Boolean = c == ' ' || c == '\r' || c == '\t'
private def isLetter(c: Char): Boolean =
  (c >= 'a' && c <= 'z') ||
  (c >= 'A' && c <= 'Z') ||
  c == '_'
private def isDigit(c: Char): Boolean = c >= '0' && c <= '9'
private def startsComment(a: Char, b: Char): Boolean = a == '/' && b == '/'

// A character outside printable ASCII may be one byte of a longer one, so show its number.
private def unexpected(c: Char): String =
  if c >= ' ' && c <= '~' then "unexpected character " + c
  else "unexpected byte " + c.toInt
