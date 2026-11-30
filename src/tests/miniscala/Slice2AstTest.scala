package miniscala

import miniscala.Ast.*
import org.scalatest.funsuite.AnyFunSuite
import miniscala.parser.Parser

import scala.runtime.stdLibPatches.Predef.assert


class Slice2AstTest extends AnyFunSuite {
  private def assertExecutableSlice(program: Exp, expected: Exp, expectedResult: Interpreter.Val): Unit = {
    // Slice the complete program backwards from the main expression's final result.
    val cfg = Ast2Cfg(program)
    val sdg = Sdg(cfg)
    val selectedNodes = Sdg.backwardsSlice(sdg, sdg.mainPdg.exit)
    val actual = Slice2Ast(selectedNodes, sdg, program)

    // Keep the required source constructs and effects while removing the explicitly unused code.
    assert(actual == expected,
      "Unexpected slice!\nProgram: " + Unparser.unparse(program) +
        "\nExpected: " + Unparser.unparse(expected) +
        "\nActual:   " + Unparser.unparse(actual))

    val reparsed = Parser.parse(Unparser.unparse(actual))
    // Generated source must preserve the reconstructed AST, including short-circuit operators.
    assert(reparsed == actual, "The emitted source changed the AST")

    val originalResult = Interpreter.eval(program, Map.empty, Map.empty, Map.empty)._1
    val slicedResult = Interpreter.eval(reparsed, Map.empty, Map.empty, Map.empty)._1
    // Check the fixture's intended result independently of the slicing implementation.
    assert(originalResult == expectedResult, "Unexpected original result")
    // Executing the reconstructed source must preserve the original program's result.
    assert(slicedResult == originalResult, "The slice changed the program's result")
  }

  test("&& slicing preserves conditional right-hand effects") {
    // Exercise both skipping and executing the right operand in the same static program shape.
    for (enabled <- List(false, true)) {
      val program = Parser.parse(s"""
        {
          val enabled = $enabled;
          val unused = 99;
          var x = 0;
          var noise = 0;
          enabled && {
            noise = 5;
            x = x + 1;
            true
          };
          x
        }
      """)
      val expected = Parser.parse(s"""
        {
          val enabled = $enabled;
          var x = 0;
          enabled && {
            x = x + 1;
            true
          };
          x
        }
      """)

      // The slice must retain && so the assignment occurs only when enabled is true.
      assertExecutableSlice(program, expected, Interpreter.IntVal(if (enabled) 1 else 0))
    }
  }

  test("|| slicing preserves conditional right-hand effects") {
    // True skips the right operand; false executes its assignment.
    for (enabled <- List(false, true)) {
      val program = Parser.parse(s"""
        {
          val enabled = $enabled;
          val unused = 99;
          var x = 0;
          var noise = 0;
          enabled || {
            noise = 5;
            x = x + 1;
            false
          };
          x
        }
      """)
      val expected = Parser.parse(s"""
        {
          val enabled = $enabled;
          var x = 0;
          enabled || {
            x = x + 1;
            false
          };
          x
        }
      """)

      // Keep || and its relevant effect, but remove the unrelated declaration and write.
      assertExecutableSlice(program, expected, Interpreter.IntVal(if (enabled) 0 else 1))
    }
  }

  test("while slicing preserves effects on every condition evaluation") {
    val program = Parser.parse("""
      {
        var checks = 0;
        var total = 0;
        var noise = 0;
        while ({ checks = checks + 1; noise = 7; checks < 3 }) {
          total = total + checks;
          noise = 9
        };
        total + checks
      }
    """)
    val expected = Parser.parse("""
      {
        var checks = 0;
        var total = 0;
        while ({ checks = checks + 1; checks < 3 }) {
          total = total + checks
        };
        total + checks
      }
    """)

    // Three condition evaluations and two body executions give checks = 3 and total = 1 + 2.
    assertExecutableSlice(program, expected, Interpreter.IntVal(6))
  }

  test("do-while slicing preserves body-first execution and condition effects") {
    val program = Parser.parse("""
      {
        var checks = 0;
        var total = 0;
        var noise = 0;
        do {
          total = total + checks + 1;
          noise = 9
        } while ({ checks = checks + 1; noise = 7; checks < 3 });
        total + checks
      }
    """)
    val expected = Parser.parse("""
      {
        var checks = 0;
        var total = 0;
        do {
          total = total + checks + 1
        } while ({ checks = checks + 1; checks < 3 });
        total + checks
      }
    """)

    // The body runs with checks = 0, 1, and 2, giving total = 6 and final checks = 3.
    assertExecutableSlice(program, expected, Interpreter.IntVal(9))
  }

  test("combined features preserve the result of a large program") {
    // Exercise every supported AST form, all operators, nested calls, and shadowed names.
    // Unused declarations, a function, and writes are mixed into the live computation.
    val program = Parser.parse("""
      {
        val base: Int = 4;
        val factor: Float = 2.0f;
        val label: String = "ok";
        val missing = null;
        val unit = ();
        val ready: Boolean = true;
        val dead = 999;
        var total: Int = 0;
        var i: Int = 0;
        var noise = 0;
        def adjust(base: Int, delta: Int): Int = {
          val local = base + delta;
          val unusedLocal = 99;
          def twice(v: Int): Int = {
            v * 2
          };
          noise = noise + 1;
          twice(local)
        };
        def unusedFunction(x) = {
          x + dead
        };
        while (i < 3) {
          total = total + i;
          noise = noise + 10;
          i = i + 1
        };
        do {
          total = total + 1;
          i = i - 1
        } while (0 < i);
        total = total + adjust(base, {
          val base = 2;
          base + 1
        });
        if (((ready & !(total <= 0)) | false) &&
            ((label + "!") == "ok!") &&
            ((missing == null) && (unit == ())) || false) {
          total = {
            val bump = -2;
            val unusedBump = 50;
            total - bump
          }
        } else {
          noise = 100;
          total = 0
        };
        noise = 200;
        ((total / 2 + total % 3) max 10) + factor
      }
    """)
    val expected = Parser.parse("""
      {
        val base: Int = 4;
        val factor: Float = 2.0f;
        val label: String = "ok";
        val missing = null;
        val unit = ();
        val ready: Boolean = true;
        var total: Int = 0;
        var i: Int = 0;
        def adjust(base: Int, delta: Int): Int = {
          val local = base + delta;
          def twice(v: Int): Int = {
            v * 2
          };
          twice(local)
        };
        while (i < 3) {
          total = total + i;
          i = i + 1
        };
        do {
          total = total + 1;
          i = i - 1
        } while (0 < i);
        total = total + adjust(base, {
          val base = 2;
          base + 1
        });
        if (((ready & !(total <= 0)) | false) &&
            ((label + "!") == "ok!") &&
            ((missing == null) && (unit == ())) || false) {
          total = {
            val bump = -2;
            total - bump
          }
        } else {
          total = 0
        };
        ((total / 2 + total % 3) max 10) + factor
      }
    """)

    // Slice backwards from the final result through the complete AST/CFG/SDG pipeline.
    val cfg = Ast2Cfg(program)
    val sdg = Sdg(cfg)
    val selectedNodes = Sdg.backwardsSlice(sdg, sdg.mainPdg.exit)
    val actual = Slice2Ast(selectedNodes, sdg, program)

    val originalResult = Interpreter.eval(program, Map.empty, Map.empty, Map.empty)._1
    val slicedResult = Interpreter.eval(actual, Map.empty, Map.empty, Map.empty)._1
    // The loops produce 6, adjust adds 14, and the branch adds 2; the final result is 14.0f.
    assert(originalResult == Interpreter.FloatVal(14.0f), "Unexpected original result")
    // Removing dead code must preserve the final value across all the combined features.
    assert(slicedResult == originalResult, "The slice changed the program's result")

    val reparsed = Parser.parse(Unparser.unparse(actual))
    // Reconstructed source must represent the same AST, including types and nested scopes.
    assert(reparsed == actual, "The emitted source changed the AST")
    

    // Retain the interacting live features while removing the explicitly unused code.
    assert(actual == expected,
      "Unexpected slice!\nExpected: " + Unparser.unparse(expected) +
        "\nActual:   " + Unparser.unparse(actual))
  }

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
          else { }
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

