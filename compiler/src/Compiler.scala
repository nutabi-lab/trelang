package compiler

import scala.collection.mutable.ArrayBuffer

// Runs the stages one after another.
// source and path have one character per byte. There is only one file so far, number 0.

// Turns tre source into C.
def compile(source: String, path: String): String =
  cgen.generate(lowerSource(source), ArrayBuffer(path))

// Prints the syntax tree. Names and types are not checked.
def dumpAst(source: String): String =
  val out = StringBuilder()
  treeprinter.printProgram(out, parseSource(source))
  out.toString

// Prints the intermediate representation.
def dumpIr(source: String): String =
  val out = StringBuilder()
  irprinter.printProgram(out, lowerSource(source))
  out.toString

private def parseSource(source: String): tree.Program =
  val tokens = lexer.lex(source, 0)
  parser.parse(tokens)

private def lowerSource(source: String): ir.Program =
  val typedTree = checker.check(parseSource(source), 0)
  lower.lower(typedTree)
