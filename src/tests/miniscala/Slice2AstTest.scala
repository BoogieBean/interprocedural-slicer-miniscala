package miniscala

import miniscala.Ast.*
import org.scalatest.funsuite.AnyFunSuite
import miniscala.parser.Parser

import scala.runtime.stdLibPatches.Predef.assert


class Slice2AstTest extends AnyFunSuite {
  test("test") {

    // Parse the original program and the expected sliced program.
    val program = Parser.parse("{}")
    val expected = Parser.parse("{}")

    // Run the actual slicing pipeline.
    val cfg = Ast2Cfg(program)
    val sdg = Sdg(cfg)
    val selectedNodes = Sdg.backwardsSlice(sdg, sdg.mainPdg.exit)
    val actual = Slice2Ast(selectedNodes, sdg, program)

    // Check that the resulting AST matches the expected AST.
    assert(
      actual == expected,
      "Unexpected slice!\n" +
        "Expected: " + Unparser.unparse(expected) + "\n" +
        "Actual:   " + Unparser.unparse(actual)
    )

    // Check that the generated source can be parsed again.
    val reparsed = Parser.parse(Unparser.unparse(actual))
    assert(reparsed == actual, "The emitted source changed the AST")

    // For these tests, the criterion is the program's final result.
    val originalResult =
      Interpreter.eval(program, Map.empty, Map.empty, Map.empty)._1

    val slicedResult =
      Interpreter.eval(reparsed, Map.empty, Map.empty, Map.empty)._1

    assert(
      slicedResult == originalResult,
      "The slice changed the program's result"
    )

    println("Test passed")
  }
}

