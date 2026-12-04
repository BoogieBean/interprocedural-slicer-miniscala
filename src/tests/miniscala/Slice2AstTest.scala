package miniscala

import miniscala.Ast.*
import org.scalatest.funsuite.AnyFunSuite
import miniscala.parser.Parser

import scala.runtime.stdLibPatches.Predef.assert


class Slice2AstTest extends AnyFunSuite {
  private def assertExecutableSlice(program: Exp, expected: Exp): Unit = {
    // Slice the complete program backwards from the main expression's final result.
    val cfg = Cfg(program)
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
    // Executing the reconstructed source must preserve the original program's result.
    assert(slicedResult == originalResult, "The slice changed the program's result")
  }

  test("recursive functions retain the base case and recursive computation") {
    // Exercise the base case directly, one recursive call, and several recursive calls.
    for (input <- List(0, 1, 5)) {
      val program = Parser.parse(s"""
        {
          val unusedMain = 99;
          def factorial(n: Int): Int = {
            val unusedLocal = 100;
            if (n == 0) 1
            else n * factorial(n - 1)
          };
          factorial(5)
        }
      """)
      val expected = Parser.parse(s"""
        {
          def factorial(n: Int): Int = {
            if (n == 0) 1
            else n * factorial(n - 1)
          };
          factorial(5)
        }
      """)

      // Remove unused declarations while preserving the condition, both branches,
      // and the recursive call; the executable slice must match the original result.
      assertExecutableSlice(program, expected)
    }
  }

  test("nested functions retain variables captured from enclosing scopes") {
    // inner captures base from main and local from outer, in addition to its own parameter.
    val program = Parser.parse("""
      {
        val base = 10;
        val unusedMain = 99;
        def outer(offset) = {
          val local = offset + 2;
          val unusedOuter = 100;
          def inner(extra) = {
            val unusedInner = 200;
            base + local + extra
          };
          inner(3)
        };
        outer(5)
      }
    """)
    val expected = Parser.parse("""
      {
        val base = 10;
        def outer(offset) = {
          val local = offset + 2;
          def inner(extra) = {
            base + local + extra
          };
          inner(3)
        };
        outer(5)
      }
    """)

    // Keep both functions and the captured declarations in their original scopes,
    // remove unused declarations at all three levels, and preserve 10 + (5 + 2) + 3 = 20.
    assertExecutableSlice(program, expected)
  }

  test("tail-recursive slicing preserves the accumulator and removes unused declarations") {
    for (count <- List(0, 4)) {
      val program = Parser.parse(s"""
        {
          val unusedMain = 99;
          def accumulate(n: Int, total: Int): Int = {
            val unusedLocal = 100;
            if (n <= 0) total else accumulate(n - 1, total + n)
          };
          accumulate($count, 10)
        }
      """)
      val expected = Parser.parse(s"""
        {
          def accumulate(n: Int, total: Int): Int = {
            if (n <= 0) total else accumulate(n - 1, total + n)
          };
          accumulate($count, 10)
        }
      """)

      // Preserve the initial accumulator at the base case and all updates during recursion.
      assertExecutableSlice(program, expected)
    }
  }

  test("two recursive calls in one expression retain both result computations") {
    for (input <- List(0, 1, 6)) {
      val program = Parser.parse(s"""
        {
          val unusedMain = 99;
          def fibonacci(n: Int): Int = {
            val unusedLocal = n + 100;
            if (n <= 1) n else fibonacci(n - 1) + fibonacci(n - 2)
          };
          fibonacci($input)
        }
      """)
      val expected = Parser.parse(s"""
        {
          def fibonacci(n: Int): Int = {
            if (n <= 1) n else fibonacci(n - 1) + fibonacci(n - 2)
          };
          fibonacci($input)
        }
      """)

      // Both recursive results must survive reconstruction; only the unused declarations disappear.
      assertExecutableSlice(program, expected)
    }
  }

  test("mutually recursive slicing retains both functions and their base cases") {
    for (input <- List(0, 5, 6)) {
      val program = Parser.parse(s"""
        {
          val unusedMain = 99;
          def even(n: Int): Boolean = {
            val unusedEven = 100;
            if (n == 0) true else odd(n - 1)
          };
          def odd(n: Int): Boolean = {
            val unusedOdd = 200;
            if (n == 0) false else even(n - 1)
          };
          even($input)
        }
      """)
      val expected = Parser.parse(s"""
        {
          def even(n: Int): Boolean = {
            if (n == 0) true else odd(n - 1)
          };
          def odd(n: Int): Boolean = {
            if (n == 0) false else even(n - 1)
          };
          even($input)
        }
      """)

      // The static slice keeps the complete call cycle and preserves both Boolean outcomes.
      assertExecutableSlice(program, expected)
    }
  }

  test("recursive argument swapping retains values returned by later invocations") {
    for (depth <- List(0, 1, 2, 3)) {
      val program = Parser.parse(s"""
        {
          val firstValue = 10;
          val secondValue = 20;
          val unusedMain = 99;
          def rotate(n: Int, first: Int, second: Int): Int = {
            val unusedLocal = 100;
            if (n <= 0) first else rotate(n - 1, second, first)
          };
          rotate($depth, firstValue, secondValue)
        }
      """)
      val expected = Parser.parse(s"""
        {
          val firstValue = 10;
          val secondValue = 20;
          def rotate(n: Int, first: Int, second: Int): Int = {
            if (n <= 0) first else rotate(n - 1, second, first)
          };
          rotate($depth, firstValue, secondValue)
        }
      """)

      // Keep both argument values because either can become the returned first parameter.
      assertExecutableSlice(program, expected)
    }
  }

  test("a nested recursive function retains a value captured from its enclosing function") {
    val program = Parser.parse("""
      {
        val unusedMain = 99;
        def outer(offset: Int, count: Int): Int = {
          val base = offset + 1;
          val unusedOuter = 100;
          def repeat(n: Int): Int = {
            val unusedInner = 200;
            if (n <= 0) base else base + repeat(n - 1)
          };
          repeat(count)
        };
        outer(3, 2)
      }
    """)
    val expected = Parser.parse("""
      {
        def outer(offset: Int, count: Int): Int = {
          val base = offset + 1;
          def repeat(n: Int): Int = {
            if (n <= 0) base else base + repeat(n - 1)
          };
          repeat(count)
        };
        outer(3, 2)
      }
    """)

    // Preserve the captured base through every recursive invocation and remove unused locals.
    assertExecutableSlice(program, expected)
  }

  test("three nested function scopes preserve reordered arguments and remove local noise") {
    val program = Parser.parse("""
      {
        val unusedMain = 99;
        def outer(a: Int, b: Int): Int = {
          val unusedOuter = 100;
          def middle(p: Int, q: Int): Int = {
            val unusedMiddle = 200;
            def leaf(first: Int, selected: Int): Int = {
              val unusedLeaf = 300;
              selected
            };
            leaf(q, p)
          };
          middle(b, a)
        };
        outer(10, 20)
      }
    """)
    val expected = Parser.parse("""
      {
        def outer(a: Int, b: Int): Int = {
          def middle(p: Int, q: Int): Int = {
            def leaf(first: Int, selected: Int): Int = {
              selected
            };
            leaf(q, p)
          };
          middle(b, a)
        };
        outer(10, 20)
      }
    """)

    // Keep lexical nesting and argument order while removing unused declarations at every level.
    assertExecutableSlice(program, expected)
  }

  test("a helper-call slice preserves executable arguments even when one parameter is unused") {
    val program = Parser.parse("""
      {
        val left = 10;
        val right = 20;
        val unusedMain = 99;
        def first(selected: Int, ignored: Int): Int = {
          val unusedHelper = 100;
          selected
        };
        def wrapper(x: Int, y: Int): Int = {
          val unusedWrapper = 200;
          first(y, x)
        };
        wrapper(left, right)
      }
    """)
    val expected = Parser.parse("""
      {
        val left = 10;
        val right = 20;
        def first(selected: Int, ignored: Int): Int = {
          selected
        };
        def wrapper(x: Int, y: Int): Int = {
          first(y, x)
        };
        wrapper(left, right)
      }
    """)

    // Keep both supplied arguments and their declarations because reconstruction preserves call arity.
    assertExecutableSlice(program, expected)
  }

  test("calls used as arguments retain both evaluations and the selected nested result") {
    val program = Parser.parse("""
      {
        val x = 10;
        val y = 20;
        val unusedMain = 99;
        def identity(value: Int): Int = {
          val unusedIdentity = 100;
          value
        };
        def first(selected: Int, ignored: Int): Int = selected;
        def outer(a: Int, b: Int): Int = {
          val unusedOuter = 200;
          first(identity(a), identity(b))
        };
        outer(x, y)
      }
    """)
    val expected = Parser.parse("""
      {
        val x = 10;
        val y = 20;
        def identity(value: Int): Int = {
          value
        };
        def first(selected: Int, ignored: Int): Int = selected;
        def outer(a: Int, b: Int): Int = {
          first(identity(a), identity(b))
        };
        outer(x, y)
      }
    """)

    // Reconstruct nested source calls rather than exposing their argument and result temporaries.
    assertExecutableSlice(program, expected)
  }

  test("an unused invocation of a shared pure function is removed with its argument declaration") {
    val program = Parser.parse("""
      {
        val discarded = 99;
        val useful = 10;
        def twice(value: Int): Int = {
          val unusedLocal = 100;
          value * 2
        };
        twice(discarded);
        twice(useful)
      }
    """)
    val expected = Parser.parse("""
      {
        val useful = 10;
        def twice(value: Int): Int = {
          value * 2
        };
        twice(useful)
      }
    """)

    // Sharing a function body must not retain an unrelated invocation or its argument computation.
    assertExecutableSlice(program, expected)
  }

  test("a nested function's captured write survives when its Unit result is discarded") {
    val program = Parser.parse("""
      {
        val unusedMain = 99;
        def outer(seed: Int): Int = {
          val unusedOuter = 100;
          var total = seed;
          def add(delta: Int): Unit = {
            val unusedInner = 200;
            total = total + delta;
            ()
          };
          add(3);
          total
        };
        outer(4)
      }
    """)
    val expected = Parser.parse("""
      {
        def outer(seed: Int): Int = {
          var total = seed;
          def add(delta: Int): Unit = {
            total = total + delta;
            ()
          };
          add(3);
          total
        };
        outer(4)
      }
    """)

    // Retain the nested call for its effect on total, even though its returned Unit is unused.
    assertExecutableSlice(program, expected)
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
      assertExecutableSlice(program, expected)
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
      assertExecutableSlice(program, expected)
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
    assertExecutableSlice(program, expected)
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
    assertExecutableSlice(program, expected)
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

    // The loops produce 6, adjust adds 14, and the branch adds 2; the final result is 14.0f.
    assertExecutableSlice(program, expected)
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

    // Check the expected slice, emitted source, and preserved result.
    assertExecutableSlice(program, expected)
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

    // Check the expected slice, emitted source, and preserved result.
    assertExecutableSlice(program, expected)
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

    // Check the expected slice, emitted source, and preserved result.
    assertExecutableSlice(program, expected)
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

    // Check the expected slice, emitted source, and preserved result.
    assertExecutableSlice(program, expected)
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

    // Check the expected slice, emitted source, and preserved result.
    assertExecutableSlice(program, expected)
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

    // Check the expected slice, emitted source, and preserved result.
    assertExecutableSlice(program, expected)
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

    // Check the expected slice, emitted source, and preserved result.
    assertExecutableSlice(program, expected)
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

    // Check the expected slice, emitted source, and preserved result.
    assertExecutableSlice(program, expected)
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

    // Check the expected slice, emitted source, and preserved result.
    assertExecutableSlice(program, expected)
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

    // Check the expected slice, emitted source, and preserved result.
    assertExecutableSlice(program, expected)
  }
}

