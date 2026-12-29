package compiler

import scala.collection.mutable.ArrayBuffer

// Turns tre source into C, one stage after another.
// source and path have one character per byte. There is only one file so far, number 0.
def compile(source: String, path: String): String =
  val tokens = lexer.lex(source, 0)
  val syntaxTree = parser.parse(tokens)
  val typedTree = checker.check(syntaxTree, 0)
  val lowered = lower.lower(typedTree)
  cgen.generate(lowered, ArrayBuffer(path))
