package miniscala

import miniscala.Ast.*
import org.scalatest.funsuite.AnyFunSuite

class IrTest extends AnyFunSuite {
  test("flattens nested blocks in evaluation order") {
    // { val x = { val y = 1; y }; x }
    //val program = Parser.parse("{ val x = { val y = 1; y }; x }")
    val yDecl = ValDecl("y", None, IntLit(1))
    val yRead = VarExp("y")
    val innerBlock = BlockExp(List(yDecl), Nil, Nil, Nil, List(yRead))
    val xDecl = ValDecl("x", None, innerBlock)
    val xRead = VarExp("x")
    val program = BlockExp(List(xDecl), Nil, Nil, Nil, List(xRead))

    val normalized = Ir.translate(program)

    // Evaluate the inner declaration before binding its result to the outer variable.
    assert(normalized.mainSteps == List(
      Ir.Simple(yDecl, yDecl),
      Ir.Simple(ValDecl("x", None, yRead), xDecl),
      Ir.Simple(xRead, xRead, Some(xRead))
    ), "Nested blocks should be flattened in evaluation order")
    // Plain nested blocks do not introduce function bodies.
    assert(normalized.functions.isEmpty, "No function bodies should be generated")
  }

  test("shadowed declarations get distinct names and their initializers use the outer scope") {
    // { val x = 1; { val x = x + 1; x }; x }
    val outer = ValDecl("x", None, IntLit(1))
    val inner = ValDecl("x", None, BinOpExp(VarExp("x"), PlusBinOp(), IntLit(1)))
    val innerRead = VarExp("x")
    val outerRead = VarExp("x")
    val block = BlockExp(List(inner), Nil, Nil, Nil, List(innerRead))
    val program = BlockExp(List(outer), Nil, Nil, Nil, List(block, outerRead))
    val normalized = Ir.translate(program)
    val declarations = normalized.mainSteps.collect {
      case Ir.Simple(declaration: ValDecl, _, _) => declaration
    }

    // Both bindings survive flattening even though their source names are identical.
    assert(declarations.size == 2)
    val innerName = declarations.last.x
    // The inner binding must not overwrite the outer binding in the flattened IR.
    assert(innerName != "x")
    // The initializer reads the outer x, the inner read uses its renamed binding,
    // and leaving the block restores the outer x. Source origins remain unchanged.
    assert(normalized.mainSteps == List(
      Ir.Simple(outer, outer),
      Ir.Simple(ValDecl(innerName, None, inner.exp), inner),
      Ir.Simple(VarExp(innerName), innerRead, Some(innerRead)),
      Ir.Simple(outerRead, outerRead, Some(outerRead))
    ))
  }

  test("a binary expression saves its left operand before the right operand overwrites it") {
    // { var x = 1; x + { x = 2; x } }
    val declaration = VarDecl("x", None, IntLit(1))
    val left = VarExp("x")
    val write = AssignmentExp("x", IntLit(2))
    val rightRead = VarExp("x")
    val right = BlockExp(Nil, Nil, Nil, Nil, List(write, rightRead))
    val sum = BinOpExp(left, PlusBinOp(), right)
    val program = BlockExp(Nil, List(declaration), Nil, Nil, List(sum))
    val normalized = Ir.translate(program)
    val savedValues = normalized.mainSteps.collect {
      case Ir.Simple(value: ValDecl, _, _) => value
    }

    // Exactly one temporary is needed to preserve the old value of x.
    assert(savedValues.size == 1)
    val savedName = savedValues.head.x
    // Saving the operand must not reuse the mutable variable's name.
    assert(savedName != "x")
    // Read x before the write, then add that saved value to the updated x.
    // The discarded assignment result does not need an extra Unit step.
    assert(normalized.mainSteps == List(
      Ir.Simple(declaration, declaration),
      Ir.Simple(ValDecl(savedName, None, left), left, Some(left)),
      Ir.Simple(write, write),
      Ir.Simple(BinOpExp(VarExp(savedName), PlusBinOp(), rightRead), sum, Some(sum))
    ))
  }

  test("an if expression assigns both branch values to one shared result") {
    val condition = BoolLit(true)
    val yes = IntLit(10)
    val no = IntLit(20)
    val program = IfThenElseExp(condition, yes, no)
    val normalized = Ir.translate(program)
    val branches = normalized.mainSteps.collect { case branch: Ir.Branch => branch }

    // A single if expression produces one branch step.
    assert(branches.size == 1)
    val branch = branches.head
    val result = normalized.mainSteps.last.asInstanceOf[Ir.Simple].code.asInstanceOf[VarExp]
    // Both paths write the same temporary, and their source values retain value-needed metadata.
    assert(branch == Ir.Branch(
      condition,
      List(Ir.Simple(AssignmentExp(result.x, yes), yes, Some(yes))),
      Some(List(Ir.Simple(AssignmentExp(result.x, no), no, Some(no)))),
      doBranch = false,
      origin = program
    ))
    // The enclosing expression reads the shared result only after the branch.
    assert(normalized.mainSteps == List(branch, Ir.Simple(result, program, Some(program))))
  }

  test("while becomes a condition-first branch with a Unit result") {
    val declaration = VarDecl("x", None, IntLit(0))
    val condition = BinOpExp(VarExp("x"), LessThanBinOp(), IntLit(3))
    val body = AssignmentExp("x", BinOpExp(VarExp("x"), PlusBinOp(), IntLit(1)))
    val loop = WhileExp(condition, body)
    val program = BlockExp(Nil, List(declaration), Nil, Nil, List(loop))
    val normalized = Ir.translate(program)
    val branch = normalized.mainSteps.collectFirst { case step: Ir.Branch => step }.get

    // The loop tests the normalized condition before entering its body.
    assert(branch.condition == condition && !branch.doBranch)
    // No else branch marks this as a loop whose body returns to the condition in the CFG.
    assert(branch.elseSteps.isEmpty)
    // The body retains its write without a discarded Unit-result step.
    assert(branch.thenSteps == List(Ir.Simple(body, body)))
    // A loop used as the final expression supplies Unit after its control-flow step.
    assert(normalized.mainSteps == List(
      Ir.Simple(declaration, declaration), branch,
      Ir.Simple(TupleExp(Nil), loop, Some(loop))
    ))
  }

  test("do-while becomes a body-first branch with a Unit result") {
    val declaration = VarDecl("x", None, IntLit(0))
    val body = AssignmentExp("x", BinOpExp(VarExp("x"), PlusBinOp(), IntLit(1)))
    val condition = BinOpExp(VarExp("x"), LessThanBinOp(), IntLit(3))
    val loop = DoWhileExp(body, condition)
    val program = BlockExp(Nil, List(declaration), Nil, Nil, List(loop))
    val normalized = Ir.translate(program)
    val branch = normalized.mainSteps.collectFirst { case step: Ir.Branch => step }.get

    // The doBranch flag tells the CFG builder to execute the body before the first check.
    assert(branch.condition == condition && branch.doBranch)
    // The absent else branch identifies the loop's back edge rather than an if/else join.
    assert(branch.elseSteps.isEmpty)
    // The body keeps its assignment as an effectful step.
    assert(branch.thenSteps == List(Ir.Simple(body, body)))
    // The final expression is Unit, with the original loop recorded as its source.
    assert(normalized.mainSteps == List(
      Ir.Simple(declaration, declaration), branch,
      Ir.Simple(TupleExp(Nil), loop, Some(loop))
    ))
  }

  test("calls evaluate arguments left to right and normalize function bodies separately") {
    // { var x = 1; def f(a, b) = a - b; f(x, { x = 2; x }) }
    val declaration = VarDecl("x", None, IntLit(1))
    val body = BinOpExp(VarExp("a"), MinusBinOp(), VarExp("b"))
    val definition = DefDecl("f", List(FunParam("a", None), FunParam("b", None)), None, body)
    val firstArgument = VarExp("x")
    val write = AssignmentExp("x", IntLit(2))
    val secondArgument = BlockExp(Nil, Nil, Nil, Nil, List(write, VarExp("x")))
    val invocation = CallExp(VarExp("f"), List(firstArgument, secondArgument))
    val program = BlockExp(Nil, List(declaration), List(definition), Nil, List(invocation))
    val normalized = Ir.translate(program)

    // A function declaration creates one separate body rather than executing it in main.
    assert(normalized.functions.size == 1)
    val function = normalized.functions.head
    val calls = normalized.mainSteps.collect { case call: Ir.Call => call }
    // The source invocation produces one call step in main.
    assert(calls.size == 1)
    val call = calls.head
    val arguments = call.arguments.map(_.asInstanceOf[VarExp])
    // The call resolves to the separately normalized declaration.
    assert(call.function == function.id && function.decl == definition)
    // Parameter order is preserved for positional argument binding.
    assert(function.parameters == List("a", "b"))
    // The function's final expression becomes an explicit return carrying its source metadata.
    assert(function.steps == List(Ir.Return(body, body, Some(body))))
    // Each argument is stored in its own temporary before invocation.
    assert(arguments.size == 2 && arguments.distinct.size == 2)
    // The first argument captures x before the second argument changes it.
    // Main finishes by reading the call result, not by inlining the function body.
    assert(normalized.mainSteps == List(
      Ir.Simple(declaration, declaration),
      Ir.Simple(ValDecl(arguments.head.x, None, firstArgument), firstArgument, Some(firstArgument)),
      Ir.Simple(write, write),
      Ir.Simple(ValDecl(arguments.last.x, None, VarExp("x")), secondArgument, Some(secondArgument)),
      Ir.Call(function.id, arguments, call.result, invocation),
      Ir.Simple(call.result.asInstanceOf[Exp], invocation, Some(invocation))
    ))
  }

  test("short-circuit expressions reject right-hand effects that cannot be safely hoisted") {
    // These right operands would not execute under short-circuit evaluation.
    val cases = List((BoolLit(false), AndAndBinOp()), (BoolLit(true), OrOrBinOp()))
    cases.foreach { case (left, operator) =>
      val declaration = VarDecl("x", None, IntLit(0))
      val right = BlockExp(Nil, Nil, Nil, Nil, List(AssignmentExp("x", IntLit(1)), BoolLit(true)))
      val expression = BinOpExp(left, operator, right)
      val program = BlockExp(Nil, List(declaration), Nil, Nil, List(expression))

      // Until conditional RHS steps are supported, translation must reject rather than hoist the write.
      val error = intercept[Ir.IrError] { Ir.translate(program) }
      // Report the unsupported expression instead of accepting an IR that changes its effects.
      assert(error.getMessage.contains("Unsupported feature"))
    }
  }
}
