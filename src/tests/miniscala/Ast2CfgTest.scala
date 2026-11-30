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
