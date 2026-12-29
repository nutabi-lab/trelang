import java.io.IOException
import java.nio.charset.StandardCharsets.ISO_8859_1
import java.nio.file.{Files, Path}

// Usage: trec FILE.tre
// Prints C to stdout. Errors go to stderr, with exit code 1.
@main def trec(args: String*): Unit =
  if args.length != 1 then stop("usage: trec FILE.tre", 2)
  val path = args(0)
  val source = readSource(path)
  try
    val c = compile(source, 0)
    System.out.write(c.getBytes(ISO_8859_1))
    System.out.flush()
  catch
    case e: CompileError => stop(formatError(path, e), 1)

// ISO-8859-1 maps every byte to one character, so positions count bytes.
def readSource(path: String): String =
  try String(Files.readAllBytes(Path.of(path)), ISO_8859_1)
  catch case _: IOException => stop("error: cannot read " + path, 2)

def formatError(path: String, e: CompileError): String =
  path + ":" + e.pos.line + ":" + e.pos.column + ": error: " + e.getMessage

def stop(message: String, code: Int): Nothing =
  System.err.println(message)
  sys.exit(code)
