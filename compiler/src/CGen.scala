package cgen

import scala.collection.mutable.ArrayBuffer

// Turns the intermediate representation into C.
// files holds the path of each source file, indexed by Pos.file.
def generate(program: ir.Program, files: ArrayBuffer[String]): String =
  errors.fail(errors.Pos(0, 1, 1), "the C output is not written yet")
