package miniscala

import miniscala.Ast.*
import org.scalatest.funsuite.AnyFunSuite
import miniscala.parser.Parser

import scala.runtime.stdLibPatches.Predef.assert


class Slice2AstTest extends AnyFunSuite {
  test("valDecls") {
    // Parse the original program and the expected sliced program.
    val program = Parser.parse("""
    { val x = 2.0f ;
      val y0 = 1.0f ;
      val y1 = (y0 + x / y0) / 2 ;
      val y2 = (y1 + x / y1) / 2 ;
      val y3 = (y2 + x / y2) / 2 ;
      val y4 = (y3 + x / y3) / 2 ;
      y4
    }
    """)
    val expected = Parser.parse("""
    { val x = 2.0f ;
      val y0 = 1.0f ;
      val y1 = (y0 + x / y0) / 2 ;
      val y2 = (y1 + x / y1) / 2 ;
      val y3 = (y2 + x / y2) / 2 ;
      val y4 = (y3 + x / y3) / 2 ;
      y4
    }
    """)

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
  }

  test("if1") {
    // Parse the original program and the expected sliced program.
    val program = Parser.parse(
      """
      {
        val x = 10;
        val y = 20;
        var z = 0;
        var useless = 0;

        if (x < 20)
          { z = z + x;
            if (z < 10) z = z + 1
            else z
          }
        else
          {useless = y};
        z
      }
      """)
    val expected = Parser.parse(
      """
      {
        val x = 10;
        var z = 0;
        if ((x < 20)) {
          z = (z + x);
          if ((z < 10)) z = (z + 1)
          else z
        } else { };
        z
      }
      """)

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
  }

  test("while1") {
    // Parse the original program and the expected sliced program.
    val program = Parser.parse(
      """
        {
          val y = 0;
          var x = 0;
          while ({y + 1; x < 0}) {
            y + 1
          } + 0;
          x
        }
        """)
    val expected = Parser.parse(
      """
        { var x = 0; x }
        """)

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
  }

  test("while2") {
    // Parse the original program and the expected sliced program.
    val program = Parser.parse(
      """
        {
          val y = 0;
          var x = 0;
          do {
            y + 1;
            x = x + 1
          }
          while (y < 0);
          if(x < 0) {
            y + 1;
            ()
          } else {
            x = x + 1
          };
          x
        }
      """)
    val expected = Parser.parse(
      """
        {
          val y = 0;
          var x = 0;
          do { x = (x + 1) }
          while ((y < 0));
          if ((x < 0)) {  }
          else { x = (x + 1) };
          x
        }
        """)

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
  }

  test("blockResult") {
    // Parse the original program and the expected sliced program.
    val program = Parser.parse(
      """
        {
          val y = 0;
          var x = 0;
          x = {
            val useless = 42;
            val z = 0;
            {
              x + 10 - z
            }
          };
          x
        }
      """)
    val expected = Parser.parse(
      """
        {
          var x = 0;
          x = {
            val z = 0;
            { ((x + 10) - z) }
          };
          x
        }
        """)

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
  }

  test("extraSdgDependencies") {
    // Parse the original program and the expected sliced program.
    val program = Parser.parse(
      """
          {
            val b = 0;
            var a = 0;
            var x = 0;
            a = 2;
            (10 / a) + {
              val useless = 5;
              10 + 1;
              useless + 1 - b;
              x = 10;
              0
            };
            x
          }
        """)
    val expected = Parser.parse(
      """
          {
            var a = 0;
            var x = 0;
            a = 2;
            ((10 / a) + {
              x = 10;
              0
            });
            x
          }
      """)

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
  }

  test("blockResultNeeded") {
    // Parse the original program and the expected sliced program.
    val program = Parser.parse(
      """
        {
          val a = 100;
          var x = 0;
          {
            val unused = {
              x = 10;
              a
            };
            ()
          };
          x
        }
      """)
    val expected = Parser.parse(
      """
        {
          val a = 100;
          var x = 0;
          {
            val unused = {
              x = 10;
              a
            }
          };
          x
        }
      """)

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
  }

  test("function1") {
    // Parse the original program and the expected sliced program.
    val program = Parser.parse(
      """
        {
          val a = 4;
          var x = 0;
          var y = 3;
          var useless = 0;

          def fun1(a) = {
            useless + 1;
            x = x + 1;
            a + x
          };
          y + fun1(y)
        }
      """)
    val expected = Parser.parse(
      """
        {
          var x = 0;
          var y = 3;
          def fun1(a) = {
            x = (x + 1);
            (a + x)
          };
          (y + fun1(y))
        }
      """)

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
  }

  test("scope3") {
    // Parse the original program and the expected sliced program.
    val program = Parser.parse(
      """
        {
          val a = 5;
          var x = 0;
          var useless = 0;
          def f() = {
            1
          };
          def func(a, b) = {
             useless = 1;
             x = x + a - b;
             x
          };
          if(x == 1) useless = 5
          else useless = 10;
          x = func(a, 2);
          x
        }
      """)
    val expected = Parser.parse(
      """
        {
          val a = 5;
          var x = 0;

          def func(a, b) = {
            x = ((x + a) - b);
            x
          };
          x = func(a, 2);
          x
        }
      """)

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
  }

  test("scope4") {
    // Parse the original program and the expected sliced program.
    val program = Parser.parse(
      """
        {
          val a = 5;
          var x = 0;
          def func1(a, b) = {
             var y = 0;
             def innerFunc1(x) = {
               y + x
             };
             innerFunc1(a);
             x = x + a - b;
             x
          };
          def func2(a) = {
               a + 1
           };
          x = func1(a, 2);
          x
        }
      """)
    val expected = Parser.parse(
      """
        { 
          val a = 5; 
          var x = 0; 
          def func1(a,b) = { 
            x = ((x + a) - b); 
            x 
          }; 
          x = func1(a,2); 
          x 
        }
      """)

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
  }
}

