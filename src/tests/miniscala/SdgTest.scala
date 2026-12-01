package miniscala

import miniscala.Ast.*
import miniscala.Ast2Cfg.{CallNode, Node}
import miniscala.parser.Parser
import org.scalatest.funsuite.AnyFunSuite


class SdgTest extends AnyFunSuite {
  private def edges(sdg: Sdg.Sdg): Set[Pdg.Edge] =
    sdg.succ.values.flatten.toSet

  // Both call sites use one parameter and leave the other unused.
  private def callsFixture(): (Ast2Cfg.Cfgs, Sdg.Sdg, List[CallNode]) = {
    val program = Parser.parse("{ def first(x, unused) = x; first(1, 2); first(3, 4) }")
    val cfg = Ast2Cfg(program)
    val sdg = Sdg(cfg)
    val calls = cfg.main.nodes.collect { case call: CallNode => call }
    (cfg, sdg, calls)
  }

  test("data edges carry captured values into functions and call results to their uses") {
    val program = Parser.parse("{ val x = 1; def f() = x; f() }")
    val cfg = Ast2Cfg(program)
    val sdg = Sdg(cfg)
    val call = cfg.main.nodes.collectFirst { case node: CallNode => node }.get
    val declaration = cfg.main.nodes.head
    val function = cfg.functions(call.function)
    val dataEdges = edges(sdg).collect {
      case edge: Pdg.DataflowEdge => (edge.from, edge.to)
    }

    // The captured declaration supplies the function's return value across graph boundaries.
    // Back in main, the after-call node supplies the final read of the call result.
    assert(dataEdges == Set(declaration -> function.exit, call.after -> cfg.main.exit))
  }

  test("control edges preserve branch dependencies and connect the main start node") {
    val program = Parser.parse("{ var x = 0; if (true) x = 1 else x = 2; x }")
    val cfg = Ast2Cfg(program)
    val sdg = Sdg(cfg)
    val condition = cfg.main.branchTargets.keys.head
    val yes = cfg.main.nodes.find(_.astNode == AssignmentExp("x", IntLit(1))).get
    val no = cfg.main.nodes.find(_.astNode == AssignmentExp("x", IntLit(2))).get
    val start = sdg.nodes.collectFirst { case node: Sdg.StartNode => node }.get
    val controlEdges = edges(sdg).collect {
      case edge: Pdg.ControlflowEdge => (edge.from, edge.to)
    }

    // The SDG's synthetic start controls every node of the main PDG.
    assert(controlEdges.filter(_._1 == start) == cfg.main.nodes.map(start -> _).toSet)
    // Taking the true branch determines whether the first assignment executes.
    assert(controlEdges.contains(condition -> yes))
    // Taking the false branch determines whether the second assignment executes.
    assert(controlEdges.contains(condition -> no))
    // The final read executes after either branch, so it is not controlled by the condition.
    assert(!controlEdges.contains(condition -> cfg.main.exit))
  }

  test("declaration edges connect a captured mutable variable to writes inside a function") {
    val program = Parser.parse("{ var x = 0; def f() = { x = 1; x }; f() }")
    val cfg = Ast2Cfg(program)
    val sdg = Sdg(cfg)
    val declaration = cfg.main.nodes.head
    val assignment = cfg.functions.values.head.nodes.find(
      node => node.astNode == AssignmentExp("x", IntLit(1))
    ).get
    val declarationEdges = edges(sdg).collect {
      case edge: Pdg.DeclarationEdge => (edge.from, edge.to)
    }

    // The function's write needs the outer declaration even though it replaces the initial value.
    assert(declarationEdges == Set(declaration -> assignment))
  }

  test("call edges connect each call and its actual inputs to the shared function") {
    val (cfg, sdg, calls) = callsFixture()
    val body = cfg.funBodies(calls.head.function)
    val start = sdg.nodes.collectFirst {
      case node: Sdg.StartNode if node.origin == body.decl => node
    }.get
    val formalInputs = sdg.nodes.collect {
      case node: Sdg.InNode if node.origin == body.origin => node
    }
    val actualInputs = calls.map { call =>
      sdg.nodes.collect { case node: Sdg.InNode if node.origin == call.origin => node }
    }
    val callEdges = edges(sdg).collect { case edge: Sdg.CallEdge => (edge.from, edge.to) }
    val expectedInputs = actualInputs.flatten.map { actual =>
      val targetName = actual.astNode.asInstanceOf[AssignmentExp].x
      val formal = formalInputs.find(node => node.getInName == targetName).get
      (actual: Node, formal: Node)
    }.toSet

    // Each declared parameter has one formal input shared by both call sites.
    assert(formalInputs.size == 2)
    // Each invocation has its own input nodes for its two arguments.
    assert(actualInputs.map(_.size) == List(2, 2))
    // Calls enter the function start, while argument transfers target the matching formal input.
    assert(callEdges == expectedInputs ++ calls.map(call => (call: Node, start: Node)))
  }

  test("summary edges connect only result-relevant inputs to each call's output") {
    val (cfg, sdg, calls) = callsFixture()
    val body = cfg.funBodies(calls.head.function)

    // Find the formal parameter x, whose value determines the result.
    val usedFormalInput = sdg.nodes.collectFirst {
      case node: Sdg.InNode
        if node.origin == body.origin &&
          node.astNode.asInstanceOf[AssignmentExp].x == body.parameters.head =>
        node
    }.get

    val allEdges = edges(sdg)
    val summaryEdges = allEdges.collect {
      case edge: Sdg.SummaryEdge => (edge.from, edge.to)
    }

    val expectedEdges = calls.map { call =>
      // Find this call's actual input connected to the used formal parameter.
      val actualInput = allEdges.collectFirst {
        case edge: Sdg.CallEdge
          if (edge.to eq usedFormalInput) &&
            (edge.from.origin eq call.origin) =>
          edge.from
      }.get

      (actualInput, call.after: Node)
    }.toSet

    // Each summary stays within its own call site.
    // The exact set also excludes summaries for the unused parameter.
    assert(summaryEdges == expectedEdges)
  }

  test("return edges connect the function exit to each call site's after-call node") {
    val (cfg, sdg, calls) = callsFixture()
    val function = cfg.functions(calls.head.function)
    val returnEdges = edges(sdg).collect { case edge: Sdg.ReturnEdge => (edge.from, edge.to) }

    // Both invocations return from the shared function exit to their own result-binding nodes.
    assert(returnEdges == calls.map(call => (function.exit, call.after: Node)).toSet)
    // Incoming lookups must contain exactly the same edges as outgoing lookups.
    assert(sdg.pred.values.flatten.toSet == edges(sdg))
  }
}
