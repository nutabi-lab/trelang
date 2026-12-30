package lexer

import scala.collection.mutable.ArrayBuffer

enum TokenKind:
  case Eof
  case Fn, Return, Let, Var
  case If, Else, True, False
  case While, Break, Continue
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
  case String

// position covers the token, a String with its quotes. It is empty for Eof.
// text is as in the source, except for a String: there it is the value, without quotes and escapes.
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
    else if c == '"' then readString()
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
    addToken(wordKind(source.substring(start, idx)), start, pos)

  def readString(): Unit =
    val pos = position()
    idx += 1
    val value = StringBuilder()
    while !take('"') do
      if atLineEnd() then failNotClosed(spanFrom(pos))
      value.append(readStringChar(pos))
    appendToken(TokenKind.String, value.toString, pos)

  // One character of a string's value. quote is where the string starts.
  def readStringChar(quote: errors.Pos): Char =
    val c = current()
    if c == '\\' then readEscape(quote)
    else
      val start = position()
      idx += 1
      if isControl(c) then errors.fail(spanFrom(start), "control character in a string")
      c

  def readEscape(quote: errors.Pos): Char =
    val backslash = position()
    idx += 1
    if atLineEnd() then failNotClosed(spanFrom(quote))
    val c = current()
    idx += 1
    escaped(c, spanFrom(backslash))

  def readSymbol(): Unit =
    val start = idx
    val pos = position()
    val c = current()
    idx += 1
    val kind = c match
      case '=' => withEqual(TokenKind.Equal, TokenKind.EqualEqual)
      case '!' => withEqual(TokenKind.Bang, TokenKind.BangEqual)
      case '+' => withEqual(TokenKind.Plus, TokenKind.PlusEqual)
      case '-' =>
        if take('>') then TokenKind.Arrow
        else withEqual(TokenKind.Minus, TokenKind.MinusEqual)
      case '*' => withEqual(TokenKind.Star, TokenKind.StarEqual)
      case '/' => withEqual(TokenKind.Slash, TokenKind.SlashEqual)
      case '%' => withEqual(TokenKind.Percent, TokenKind.PercentEqual)
      case '<' =>
        if take('<') then withEqual(TokenKind.LeftShift, TokenKind.LeftShiftEqual)
        else withEqual(TokenKind.Less, TokenKind.LessEqual)
      case '>' =>
        if take('>') then withEqual(TokenKind.RightShift, TokenKind.RightShiftEqual)
        else withEqual(TokenKind.Greater, TokenKind.GreaterEqual)
      case '&' =>
        if take('&') then TokenKind.AmpersandAmpersand
        else withEqual(TokenKind.Ampersand, TokenKind.AmpersandEqual)
      case '^' => withEqual(TokenKind.Caret, TokenKind.CaretEqual)
      case '|' =>
        if take('|') then TokenKind.PipePipe
        else withEqual(TokenKind.Pipe, TokenKind.PipeEqual)
      case '(' => TokenKind.LeftParen
      case ')' => TokenKind.RightParen
      case '{' => TokenKind.LeftBrace
      case '}' => TokenKind.RightBrace
      case ',' => TokenKind.Comma
      case ':' => TokenKind.Colon
      case ';' => TokenKind.Semicolon
      case _ => errors.fail(spanFrom(pos), unexpected(c))
    addToken(kind, start, pos)

  // Picks the kind of an operator that may have an = directly after it, and takes the =.
  def withEqual(plain: TokenKind, withIt: TokenKind): TokenKind =
    if take('=') then withIt
    else plain

  // Takes the next character if it is c.
  def take(c: Char): Boolean =
    val found = !atEnd() && current() == c
    if found then idx += 1
    found

  // For a token whose text is its source, from start to here.
  def addToken(kind: TokenKind, start: Int, pos: errors.Pos): Unit =
    appendToken(kind, source.substring(start, idx), pos)

  def appendToken(kind: TokenKind, text: String, pos: errors.Pos): Unit =
    tokens.append(Token(kind, spanFrom(pos), text, newlineSeen))
    newlineSeen = false

  def atEnd(): Boolean = idx >= sourceLength
  // A line may also end in \r\n.
  def atLineEnd(): Boolean = atEnd() || current() == '\n' || (current() == '\r' && peek() == '\n')
  def current(): Char = source.charAt(idx)
  def peek(): Char = if idx + 1 < sourceLength then source.charAt(idx + 1) else '\u0000'
  // The empty position of the next character.
  def position(): errors.Pos = errors.emptyPos(file, line, idx - lineStart + 1)
  // From start up to the next character.
  def spanFrom(start: errors.Pos): errors.Pos = errors.join(start, position())

private def wordKind(word: String): TokenKind = word match
  case "fn" => TokenKind.Fn
  case "return" => TokenKind.Return
  case "let" => TokenKind.Let
  case "var" => TokenKind.Var
  case "if" => TokenKind.If
  case "else" => TokenKind.Else
  case "true" => TokenKind.True
  case "false" => TokenKind.False
  case "while" => TokenKind.While
  case "break" => TokenKind.Break
  case "continue" => TokenKind.Continue
  case "_" => TokenKind.Underscore
  case _ => TokenKind.Name

private def escaped(c: Char, escape: errors.Pos): Char = c match
  case 'n' => '\n'
  case 't' => '\t'
  case 'r' => '\r'
  case '\\' => '\\'
  case '"' => '"'
  case '\'' => '\''
  case _ => errors.fail(escape, "unknown escape")

private def failNotClosed(string: errors.Pos): Nothing =
  errors.fail(string, "string is not closed")

private def isControl(c: Char): Boolean = c < ' ' || c == '\u007f'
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
