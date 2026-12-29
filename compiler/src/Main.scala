package main

import java.io.IOException
import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}
import java.nio.file.{Files, Path}

// Usage: trec FILE.tre
// Prints C to stdout. Errors go to stderr, with exit code 1.
@main def trec(args: String*): Unit =
  if args.length != 1 then stop("usage: trec FILE.tre", 2)
  val path = args(0)
  val shownPath = bytePath(path)
  val source = readSource(path)
  try
    val c = compiler.compile(source, shownPath)
    System.out.write(c.getBytes(ISO_8859_1))
    // Flushes too. System.out reports a failed write in no other way.
    if System.out.checkError() then stop("error: cannot write the output", 2)
  catch
    case e: errors.CompileError => stop(formatError(shownPath, e), 1)

// ISO-8859-1 maps every byte to one character, so positions count bytes.
private def readSource(path: String): String =
  try String(Files.readAllBytes(Path.of(path)), ISO_8859_1)
  catch case _: IOException => stop("error: cannot read " + bytePath(path), 2)

// The path with one character per byte, like the source. Only for output, not for opening files.
private def bytePath(path: String): String = String(path.getBytes(UTF_8), ISO_8859_1)

def formatError(path: String, e: errors.CompileError): String =
  path + ":" + e.pos.line + ":" + e.pos.column + ": error: " + e.getMessage

// message has one character per byte. println would damage it in some locales.
private def stop(message: String, code: Int): Nothing =
  System.err.write(message.getBytes(ISO_8859_1))
  System.err.write('\n')
  System.err.flush()
  sys.exit(code)
