package reporter

// The message for a compile error: where it is, then the source line with ^ under the wrong part.
// source has one character per byte. There is no newline at the end.
def formatError(path: String, source: String, e: errors.CompileError): String =
  val out = StringBuilder()
  appendMessage(out, path, e)
  if !isEmpty(e.pos) then appendMarkedLine(out, source, e.pos)
  out.toString

private def appendMessage(out: StringBuilder, path: String, e: errors.CompileError): Unit =
  out.append(path)
  out.append(':')
  out.append(e.pos.line)
  out.append(':')
  out.append(e.pos.column)
  out.append(": error: ")
  out.append(e.getMessage)

// Both lines start with a newline.
private def appendMarkedLine(out: StringBuilder, source: String, pos: errors.Pos): Unit =
  val start = lineStart(source, pos.line)
  val end = lineEnd(source, start)
  val first = start + pos.column - 1
  // A range that goes on to a later line is marked to the end of the code on this one.
  val afterLast = if pos.endLine > pos.line then codeEnd(source, start, end) else start + pos.endColumn - 1
  out.append('\n')
  appendSourceLine(out, source, start, end)
  out.append('\n')
  appendPadding(out, source, start, first)
  appendCarets(out, source, first, afterLast)

// The index of the first character of the line.
private def lineStart(source: String, line: Int): Int =
  var idx = 0
  var current = 1
  while current < line do
    if source.charAt(idx) == '\n' then current += 1
    idx += 1
  idx

// The index of the \n or \r\n that ends the line, or the length of the source.
private def lineEnd(source: String, start: Int): Int =
  var idx = start
  while idx < source.length() && source.charAt(idx) != '\n' do idx += 1
  if idx < source.length() && idx > start && source.charAt(idx - 1) == '\r' then idx - 1
  else idx

// The index after the last character of the line that is not in a comment, a space or a tab.
private def codeEnd(source: String, start: Int, end: Int): Int =
  var idx = commentStart(source, start, end)
  while idx > start && isBlank(source.charAt(idx - 1)) do idx -= 1
  idx

// The index of the // that starts the line's comment, or end.
private def commentStart(source: String, start: Int, end: Int): Int =
  var idx = start
  while idx < end && !source.startsWith("//", idx) do
    if source.charAt(idx) == '"' then idx = afterString(source, idx, end)
    else idx += 1
  idx

// The index after the string that starts at quote, or end.
private def afterString(source: String, quote: Int, end: Int): Int =
  var idx = quote + 1
  while idx < end && source.charAt(idx) != '"' do
    if source.charAt(idx) == '\\' then idx += 2
    else idx += 1
  if idx < end then idx + 1
  else end

// Control characters could change the terminal's colors or move its cursor.
private def appendSourceLine(out: StringBuilder, source: String, start: Int, end: Int): Unit =
  for idx <- start until end do
    val c = source.charAt(idx)
    if isControl(c) && c != '\t' then out.append(' ')
    else out.append(c)

// As wide as the source from start to end. A tab stays a tab, so that both lines move alike.
private def appendPadding(out: StringBuilder, source: String, start: Int, end: Int): Unit =
  for idx <- start until end do
    val c = source.charAt(idx)
    if c == '\t' then out.append('\t')
    else if !isContinuation(c) then out.append(' ')

// One ^ for each character from start to end, and at least one.
private def appendCarets(out: StringBuilder, source: String, start: Int, end: Int): Unit =
  var count = 0
  for idx <- start until end do
    if !isContinuation(source.charAt(idx)) then
      out.append('^')
      count += 1
  if count == 0 then out.append('^')

private def isEmpty(pos: errors.Pos): Boolean =
  pos.line == pos.endLine && pos.column == pos.endColumn

private def isBlank(c: Char): Boolean = c == ' ' || c == '\t'

private def isControl(c: Char): Boolean = c < ' ' || c == '\u007f'

// A byte of a UTF-8 character after its first.
private def isContinuation(c: Char): Boolean = c >= '\u0080' && c <= '\u00bf'
