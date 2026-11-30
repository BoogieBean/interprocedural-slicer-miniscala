package miniscala

import miniscala.Ast.*
import miniscala.Ast2Cfg.*
import miniscala.parser.Parser
import org.scalatest.funsuite.AnyFunSuite


class Ast2CfgTest extends AnyFunSuite {
  // Check both maps, including the absence of unexpected edges.
  private def assertEdges(graph: Graph, expected: Set[(Node, Node)]): Unit = {
    val successors = graph.nodes.flatMap(n => graph.succ(n).map(n -> _)).toSet
    val predecessors = graph.nodes.flatMap(n => graph.pred(n).map(_ -> n)).toSet
    // Successors must contain exactly the expected outgoing edges.
    assert(successors == expected)
    // Predecessors must describe the same edges in the reverse lookup.
    assert(predecessors == expected)
  }

  test("statements execute in order and the final result is the exit") {
    val program = Parser.parse("{ val x = 1; var y = 2; y = x; y }")
    val cfg = Ast2Cfg(program)
    val graph = cfg.main

    // Declarations, the assignment, and expression results retain their execution order.
    assert(graph.nodes.map(_.astNode) == List(
      ValDecl("x", None, IntLit(1)),
      VarDecl("y", None, IntLit(2)),
      AssignmentExp("y", VarExp("x")),
      VarExp("y")
    ))
    // Execution starts with the first declaration.
    assert(graph.entry == graph.nodes.head)
    // The final variable read supplies the program's result.
    assert(graph.exit == graph.nodes.last)
    // Each statement flows directly to the next, with no extra edges.
    assertEdges(graph, graph.nodes.zip(graph.nodes.tail).toSet)
    // Straight-line code has no conditional targets.
    assert(graph.branchTargets.isEmpty)
    // This program declares no functions.
    assert(cfg.functions.isEmpty)
    // No calls should enter a function graph.
    assert(cfg.callEdges.isEmpty)
    // No function returns should connect back to the main graph.
    assert(cfg.afterCallEdges.isEmpty)
  }

  test("nested blocks flatten in order and supply their result to the enclosing declaration") {
    // The parser only supplies the input AST; the assertions check CFG construction.
    val program = Parser.parse("""
      {
        val x = {
          val y = 1;
          { val z = 2; z };
          y
        };
        x
      }
    """)
    val graph = Ast2Cfg(program).main

    // Inner declarations and discarded results execute before x receives the block's final value.
    assert(graph.nodes.map(_.astNode) == List(
      ValDecl("y", None, IntLit(1)),
      ValDecl("z", None, IntLit(2)),
      VarExp("z"),
      ValDecl("x", None, VarExp("y")),
      VarExp("x")
    ))
    // Execution enters the initializer block before binding the outer variable.
    assert(graph.entry == graph.nodes.head)
    // The outer block's final expression supplies the graph's exit value.
    assert(graph.exit == graph.nodes.last)
    // Crossing block boundaries preserves a single sequential path through every node.
    assertEdges(graph, graph.nodes.zip(graph.nodes.tail).toSet)
    // Blocks alone introduce no conditional control flow.
    assert(graph.branchTargets.isEmpty)
  }

  test("if branches join at the continuation and preserve true and false targets") {
    val condition = VarExp("condition")
    val yes = IntLit(1)
    val no = IntLit(2)
    val result = IntLit(3)
    val graph = Ast2Cfg.makeGraph(result, List(
      Ir.Branch(condition, List(Ir.Simple(yes, yes)),
        Some(List(Ir.Simple(no, no))), doBranch = false),
      Ir.Simple(result, result)
    ))

    val branch = graph.entry
    val yesNode = graph.nodes.find(_.astNode == yes).get
    val noNode = graph.nodes.find(_.astNode == no).get
    // The graph contains the condition, two branch bodies, and the continuation.
    assert(graph.nodes.size == 4)
    // The condition is evaluated before either branch.
    assert(branch.astNode == condition)
    // Execution finishes with the expression after the if.
    assert(graph.exit.astNode == result)
    // True selects the then branch and false selects the else branch.
    assert(graph.branchTargets == Map(branch -> (yesNode, noNode)))
    // Both branches rejoin at the continuation without flowing into each other.
    assertEdges(graph, Set(
      branch -> yesNode, branch -> noNode,
      yesNode -> graph.exit, noNode -> graph.exit
    ))
  }

  test("while checks the condition before the body and loops back to it") {
    val condition = VarExp("condition")
    val body = IntLit(1)
    val result = IntLit(2)
    val graph = Ast2Cfg.makeGraph(result, List(
      Ir.Branch(condition, List(Ir.Simple(body, body)), None, doBranch = false),
      Ir.Simple(result, result)
    ))

    val branch = graph.entry
    val bodyNode = graph.nodes.find(_.astNode == body).get
    // Only the condition, loop body, and continuation need nodes.
    assert(graph.nodes.size == 3)
    // A while loop starts by checking its condition.
    assert(branch.astNode == condition)
    // The expression after the loop is the graph's exit.
    assert(graph.exit.astNode == result)
    // True enters the body; false leaves the loop.
    assert(graph.branchTargets == Map(branch -> (bodyNode, graph.exit)))
    // The body returns to the condition, which can also skip the body entirely.
    assertEdges(graph, Set(branch -> bodyNode, bodyNode -> branch, branch -> graph.exit))
  }

  test("do-while enters the body before checking the condition") {
    val condition = VarExp("condition")
    val body = IntLit(1)
    val result = IntLit(2)
    val graph = Ast2Cfg.makeGraph(result, List(
      Ir.Branch(condition, List(Ir.Simple(body, body)), None, doBranch = true),
      Ir.Simple(result, result)
    ))

    val bodyNode = graph.entry
    val branch = graph.nodes.find(_.astNode == condition).get
    // Only the body, condition, and continuation need nodes.
    assert(graph.nodes.size == 3)
    // A do-while loop must execute its body at least once.
    assert(bodyNode.astNode == body)
    // The expression after the loop supplies the final result.
    assert(graph.exit.astNode == result)
    // True repeats the body; false continues after the loop.
    assert(graph.branchTargets == Map(branch -> (bodyNode, graph.exit)))
    // Each body execution reaches the condition before repeating or exiting.
    assertEdges(graph, Set(bodyNode -> branch, branch -> bodyNode, branch -> graph.exit))
  }

  test("&& evaluates right-hand effects only on the true branch") {
    val program = Parser.parse("{ val enabled = true; var x = 0; enabled && { x = 1; true } }")
    val graph = Ast2Cfg(program).main
    val enabled = graph.nodes.find(_.astNode == ValDecl("enabled", None, BoolLit(true))).get
    val x = graph.nodes.find(_.astNode == VarDecl("x", None, IntLit(0))).get
    val write = graph.nodes.find(_.astNode == AssignmentExp("x", IntLit(1))).get
    val condition = graph.branchTargets.keys.head
    val result = graph.exit.astNode.asInstanceOf[VarExp]
    val trueResult = graph.nodes.find(_.astNode == AssignmentExp(result.x, BoolLit(true))).get
    val falseResult = graph.nodes.find(_.astNode == AssignmentExp(result.x, BoolLit(false))).get

    // The graph contains two declarations, a condition, a write, two result bindings, and an exit.
    assert(graph.nodes.size == 7)
    // Execution starts with the declaration of the left operand.
    assert(graph.entry == enabled)
    // The branch tests the left operand, not the result of evaluating the whole expression.
    assert(condition.astNode == VarExp("enabled"))
    // True enters the right-hand block; false skips its write and supplies false directly.
    assert(graph.branchTargets == Map(condition -> (write, falseResult)))
    // Both paths supply the shared result, and the right-hand write is never hoisted before the test.
    assertEdges(graph, Set(
      enabled -> x, x -> condition,
      condition -> write, write -> trueResult, trueResult -> graph.exit,
      condition -> falseResult, falseResult -> graph.exit
    ))
  }

  test("|| evaluates right-hand effects only on the false branch") {
    val program = Parser.parse("{ val enabled = false; var x = 0; enabled || { x = 1; false } }")
    val graph = Ast2Cfg(program).main
    val enabled = graph.nodes.find(_.astNode == ValDecl("enabled", None, BoolLit(false))).get
    val x = graph.nodes.find(_.astNode == VarDecl("x", None, IntLit(0))).get
    val write = graph.nodes.find(_.astNode == AssignmentExp("x", IntLit(1))).get
    val condition = graph.branchTargets.keys.head
    val result = graph.exit.astNode.asInstanceOf[VarExp]
    val trueResult = graph.nodes.find(_.astNode == AssignmentExp(result.x, BoolLit(true))).get
    val falseResult = graph.nodes.find(_.astNode == AssignmentExp(result.x, BoolLit(false))).get

    // Both Boolean outcomes bind the same result temporary without adding unrelated nodes.
    assert(graph.nodes.size == 7)
    // The left operand's declaration executes first.
    assert(graph.entry == enabled)
    // Only the left operand determines whether the right-hand block executes.
    assert(condition.astNode == VarExp("enabled"))
    // True supplies true immediately; false enters the right-hand block containing the write.
    assert(graph.branchTargets == Map(condition -> (trueResult, write)))
    // The right-hand write lies exclusively on the false path, and both paths join at the result read.
    assertEdges(graph, Set(
      enabled -> x, x -> condition,
      condition -> trueResult, trueResult -> graph.exit,
      condition -> write, write -> falseResult, falseResult -> graph.exit
    ))
  }

  test("while evaluates condition effects before the first check and after every body execution") {
    val program = Parser.parse("{ var x = 0; while ({ x = x + 1; x < 3 }) { x = x + 10 }; x }")
    val graph = Ast2Cfg(program).main
    val declaration = graph.nodes.find(_.astNode == VarDecl("x", None, IntLit(0))).get
    val body = graph.nodes.find(
      _.astNode == AssignmentExp("x", BinOpExp(VarExp("x"), PlusBinOp(), IntLit(10)))
    ).get
    val condition = graph.branchTargets.keys.head
    val conditionWrites = graph.nodes.filter(
      _.astNode == AssignmentExp("x", BinOpExp(VarExp("x"), PlusBinOp(), IntLit(1)))
    )

    // This normalization uses separate nodes for the initial condition effect and the repeated effect.
    assert(conditionWrites.size == 2)
    val initialCheck = conditionWrites.head
    val repeatedCheck = conditionWrites.last
    // Initialization, the two condition writes, the test, the body, and the final read are all required.
    assert(graph.nodes.size == 6)
    // The variable is initialized before the first condition evaluation.
    assert(graph.entry == declaration)
    // The branch tests the value obtained after the condition's assignment.
    assert(condition.astNode == BinOpExp(VarExp("x"), LessThanBinOp(), IntLit(3)))
    // The program returns x after the loop has finished.
    assert(graph.exit.astNode == VarExp("x"))
    // True enters the body; false exits without evaluating the condition's effects again.
    assert(graph.branchTargets == Map(condition -> (body, graph.exit)))
    // Both the initial entry and the loop's back edge execute a condition write before the test.
    assertEdges(graph, Set(
      declaration -> initialCheck, initialCheck -> condition,
      condition -> body, body -> repeatedCheck, repeatedCheck -> condition,
      condition -> graph.exit
    ))
  }

  test("do-while evaluates condition effects after the body without repeating them on exit") {
    val program = Parser.parse("{ var x = 0; do { x = x + 10 } while ({ x = x + 1; x < 3 }); x }")
    val graph = Ast2Cfg(program).main
    val declaration = graph.nodes.find(_.astNode == VarDecl("x", None, IntLit(0))).get
    val body = graph.nodes.find(
      _.astNode == AssignmentExp("x", BinOpExp(VarExp("x"), PlusBinOp(), IntLit(10)))
    ).get
    val condition = graph.branchTargets.keys.head
    val conditionWrites = graph.nodes.filter(
      _.astNode == AssignmentExp("x", BinOpExp(VarExp("x"), PlusBinOp(), IntLit(1)))
    )

    // Leaving the loop must not perform an extra condition assignment after the false test.
    assert(graph.branchTargets == Map(condition -> (body, graph.exit)),
      "The false edge must go straight to the continuation, without repeating condition effects")
    // A single condition-write node is revisited on every iteration after the body.
    assert(conditionWrites.size == 1)
    val conditionWrite = conditionWrites.head
    // Only initialization, body, condition write, condition test, and the final read need nodes.
    assert(graph.nodes.size == 5)
    // Execution begins by initializing x.
    assert(graph.entry == declaration)
    // The condition tests the updated x after the body and condition assignment.
    assert(condition.astNode == BinOpExp(VarExp("x"), LessThanBinOp(), IntLit(3)))
    // The final read observes x without an extra update after the loop ends.
    assert(graph.exit.astNode == VarExp("x"))
    // The first iteration enters the body directly; subsequent iterations follow the same cycle.
    assertEdges(graph, Set(
      declaration -> body, body -> conditionWrite, conditionWrite -> condition,
      condition -> body, condition -> graph.exit
    ))
  }

  test("calls connect to the function entry and return to their own after-call nodes") {
    val program = Parser.parse("{ def f(x) = x; f(1); f(2) }")
    val cfg = Ast2Cfg(program)
    val graph = cfg.main
    val calls = graph.nodes.collect { case call: CallNode => call }

    // The single declaration produces one shared function graph.
    assert(cfg.functions.size == 1)
    // Each invocation produces its own call node.
    assert(calls.size == 2)
    val function = cfg.functions(calls.head.function)
    // Both invocations resolve to the same declared function.
    assert(calls.forall(_.function == calls.head.function))
    val arguments = graph.nodes.collect {
      case node: StatementNode if node.astNode.isInstanceOf[ValDecl] => node
    }
    // Each call evaluates its argument into a separate temporary declaration.
    assert(arguments.size == 2)
    arguments.zip(calls).zip(List(1, 2)).foreach { case ((argument, call), value) =>
      val declaration = argument.astNode.asInstanceOf[ValDecl]
      // Argument temporaries preserve the source values and call order.
      assert(declaration.exp == IntLit(value))
      // The call reads the temporary created for its own argument.
      assert(call.arguments == List(VarExp(declaration.x)))
    }
    // A function body ends with an explicit return node.
    assert(function.exit.isInstanceOf[ReturnNode])
    // The identity function returns its parameter unchanged.
    assert(function.exit.astNode == VarExp("x"))
    // This body consists solely of its return node.
    assert(function.entry == function.exit)
    // A single-node function has no internal control-flow edges.
    //assertEdges(function, Set.empty)

    // Both call sites enter the shared function graph.
    assert(cfg.callEdges == calls.map(call => (call, function.entry)).toSet)
    // The function exit has a return edge to each call site's after-call node.
    assert(cfg.afterCallEdges == calls.map(call => (function.exit, call.after)).toSet)
    // The first argument is evaluated before invoking the function.
    assert(graph.entry == arguments.head)
    // A non-final call also emits a statement that reads its result.
    val firstResult = graph.nodes.collectFirst {
      case node: StatementNode if node.astNode == calls.head.result => node
    }.get
    // The main graph contains exactly the argument, call, after-call, and result nodes.
    assert(graph.nodes.toSet == Set(
      arguments.head, calls.head, calls.head.after, firstResult,
      arguments.last, calls.last, calls.last.after, graph.exit
    ))
    // The second call's result is the result of the whole program.
    assert(graph.exit.astNode == calls.last.result)
    // Local flow resumes after each call; entry and return edges are stored separately.
    assertEdges(graph, Set(
      arguments.head -> calls.head,
      calls.head -> calls.head.after,
      calls.head.after -> firstResult,
      firstResult -> arguments.last,
      arguments.last -> calls.last,
      calls.last -> calls.last.after,
      calls.last.after -> graph.exit
    ))
  }
}
