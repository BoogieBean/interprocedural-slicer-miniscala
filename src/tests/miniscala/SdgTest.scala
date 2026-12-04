package miniscala

import miniscala.Ast.*
import miniscala.Cfg.{CallNode, Node}
import miniscala.parser.Parser
import org.scalatest.funsuite.AnyFunSuite


class SdgTest extends AnyFunSuite {
  private def edges(sdg: Sdg.Sdg): Set[Pdg.Edge] =
    sdg.succ.values.flatten.toSet

  private def build(source: String): (Cfg.Cfgs, Sdg.Sdg) = {
    val cfg = Cfg(Parser.parse(source))
    (cfg, Sdg(cfg))
  }

  private def calls(graph: Cfg.Graph): List[CallNode] =
    graph.nodes.collect { case call: CallNode => call }

  private def node(graph: Cfg.Graph, ast: AstNode): Node = {
    val matches = graph.nodes.filter(_.astNode == ast)
    assert(matches.size == 1, s"Expected one node for $ast, found ${matches.size}")
    matches.head
  }

  private def actualInput(sdg: Sdg.Sdg, call: CallNode, index: Int): Sdg.InNode = {
    val matches = sdg.nodes.collect {
      case input: Sdg.InNode if (input.origin eq call.origin) && (input.astNode match {
        case AssignmentExp(_, rhs) => rhs == call.arguments(index)
        case _ => false
      }) => input
    }
    assert(matches.size == 1, s"Expected one actual input for argument $index of $call")
    matches.head
  }

  private def summaryInputs(sdg: Sdg.Sdg, call: CallNode): Set[Node] =
    edges(sdg).collect { case Sdg.SummaryEdge(from, to) if to eq call.after => from }

  // Both call sites use one parameter and leave the other unused.
  private def callsFixture(): (Cfg.Cfgs, Sdg.Sdg, List[CallNode]) = {
    val program = Parser.parse("{ def first(x, unused) = x; first(1, 2); first(3, 4) }")
    val cfg = Cfg(program)
    val sdg = Sdg(cfg)
    val calls = cfg.main.nodes.collect { case call: CallNode => call }
    (cfg, sdg, calls)
  }

  test("data edges carry captured values into functions and call results to their uses") {
    val program = Parser.parse("{ val x = 1; def f() = x; f() }")
    val cfg = Cfg(program)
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
    val cfg = Cfg(program)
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
    val cfg = Cfg(program)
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

  test("without functions the SDG slice agrees with the intraprocedural slice") {
    val (cfg, sdg) = build("{ val useful = 2; val unused = 99; useful + 1 }")
    val slice = Sdg.backwardsSlice(sdg, cfg.main.exit)

    assert(slice.intersect(cfg.main.nodes.toSet) == Pdg.backwardSlice(Pdg(cfg.main), cfg.main.exit))
    assert(!slice.contains(node(cfg.main, ValDecl("unused", None, IntLit(99)))))
    assert(!edges(sdg).exists {
      case _: Sdg.CallEdge | _: Sdg.ReturnEdge | _: Sdg.SummaryEdge => true
      case _ => false
    })
  }

  test("a zero-argument constant function needs a return edge but no parameter nodes or summaries") {
    val (cfg, sdg) = build("{ val noise = 99; def answer(): Int = 42; answer() }")
    val call = calls(cfg.main).head
    val function = cfg.functions(call.function)
    val slice = Sdg.backwardsSlice(sdg, cfg.main.exit)

    assert(!sdg.nodes.exists(_.isInstanceOf[Sdg.InNode]))
    assert(summaryInputs(sdg, call).isEmpty)
    assert(edges(sdg).collect { case Sdg.ReturnEdge(from, to) => (from, to) } ==
      Set(function.exit -> call.after))
    assert(Set[Node](call, call.after, function.exit, cfg.main.exit).subsetOf(slice))
    assert(!slice.contains(node(cfg.main, ValDecl("noise", None, IntLit(99)))))
  }

  test("a constant function with entirely unused parameters constructs successfully without summaries") {
    val (cfg, sdg) = build("{ def constant(x: Int, y: Int): Int = 7; constant(10, 20) }")
    val call = calls(cfg.main).head

    // Even when no formal input reaches any body node, actual/formal transfers still exist.
    assert(actualInput(sdg, call, 0) ne actualInput(sdg, call, 1))
    assert(summaryInputs(sdg, call).isEmpty)
    assert(Sdg.backwardsSlice(sdg, cfg.main.exit).contains(cfg.functions(call.function).exit))
  }

  test("argument position determines which actual input receives a summary") {
    val (cfg, sdg) = build(
      "{ def middle(first: Int, selected: Int, last: Int): Int = selected; middle(11, 22, 33) }"
    )
    val call = calls(cfg.main).head
    val body = cfg.funBodies(call.function)
    val inputs = call.arguments.indices.map(i => actualInput(sdg, call, i)).toList

    inputs.zip(body.parameters).foreach { case (actual, parameter) =>
      val targets = edges(sdg).collect {
        case Sdg.CallEdge(from, formal: Sdg.InNode) if from eq actual => formal
      }
      assert(targets.size == 1)
      assert(Pdg.defines(targets.head) == Set(parameter))
    }
    assert(summaryInputs(sdg, call) == Set(inputs(1)))
  }

  test("a parameter used only to select the returned branch has a summary dependency") {
    val (cfg, sdg) = build(
      "{ def choose(flag: Boolean, unused: Int): Int = if (flag) 10 else 20; choose(true, 99) }"
    )
    val call = calls(cfg.main).head

    // There is a control dependence on flag even though neither return expression reads it.
    assert(summaryInputs(sdg, call) == Set(actualInput(sdg, call, 0)))
    val slice = Sdg.backwardsSlice(sdg, cfg.main.exit)
    assert(slice.contains(actualInput(sdg, call, 0)))
    assert(!slice.contains(actualInput(sdg, call, 1)))
  }

  test("slicing one call result does not pull in another invocation of the same pure function") {
    val (cfg, sdg) = build(
      "{ def identity(x: Int): Int = x; identity(111); identity(222) }"
    )
    val invocations = calls(cfg.main)
    assert(invocations.size == 2)
    val first = invocations.head
    val second = invocations.last
    val slice = Sdg.backwardsSlice(sdg, cfg.main.exit)

    assert(Set[Node](second, second.after, actualInput(sdg, second, 0),
      cfg.functions(second.function).exit).subsetOf(slice))
    assert(!slice.contains(first))
    assert(!slice.contains(first.after))
    assert(!slice.contains(actualInput(sdg, first, 0)))
    // Also exclude the first invocation's evaluated argument, not just its call nodes.
    assert(!slice.contains(node(cfg.main, ValDecl(first.arguments.head.asInstanceOf[VarExp].x,
      None, IntLit(111)))))
  }

  test("a criterion inside a shared function considers every calling context") {
    val (cfg, sdg) = build(
      "{ def twice(x: Int): Int = x * 2; twice(3); twice(8) }"
    )
    val invocations = calls(cfg.main)
    val function = cfg.functions(invocations.head.function)
    val slice = Sdg.backwardsSlice(sdg, function.exit)

    // With no particular calling context in the criterion, both inputs can reach the return.
    invocations.foreach { call =>
      assert(slice.contains(call))
      assert(slice.contains(actualInput(sdg, call, 0)))
    }
    // The later main result is a use of the return, not a dependency of it.
    assert(!slice.contains(cfg.main.exit))
  }

  test("summaries propagate through a helper call with swapped arguments") {
    val (cfg, sdg) = build("""
      {
        def first(a: Int, b: Int): Int = a;
        def wrapper(x: Int, y: Int): Int = first(y, x);
        wrapper(10, 20)
      }
    """)
    val outer = calls(cfg.main).head
    val inner = calls(cfg.functions(outer.function)).head

    assert(summaryInputs(sdg, inner) == Set(actualInput(sdg, inner, 0)))
    // wrapper's second argument becomes first's first argument.
    assert(summaryInputs(sdg, outer) == Set(actualInput(sdg, outer, 1)))
    val slice = Sdg.backwardsSlice(sdg, cfg.main.exit)
    assert(slice.contains(inner))
    assert(slice.contains(cfg.functions(inner.function).exit))
    assert(!slice.contains(actualInput(sdg, outer, 0)))
  }

  test("a nested function receives a value computed from its enclosing function's parameter") {
    val (cfg, sdg) = build("""
      {
        def outer(seed: Int, unused: Int): Int = {
          val scaled = seed * 2;
          def inner(): Int = scaled + 1;
          inner()
        };
        outer(7, 99)
      }
    """)
    val outer = calls(cfg.main).head
    val outerGraph = cfg.functions(outer.function)
    val inner = calls(outerGraph).head
    val scaled = outerGraph.nodes.find(_.astNode match {
      case ValDecl("scaled", _, _) => true
      case _ => false
    }).get
    val innerReturn = cfg.functions(inner.function).exit

    assert(edges(sdg).exists {
      case edge: Pdg.DataflowEdge => (edge.from eq scaled) && (edge.to eq innerReturn)
      case _ => false
    })
    assert(summaryInputs(sdg, outer) == Set(actualInput(sdg, outer, 0)))
    assert(Set(scaled, innerReturn).subsetOf(Sdg.backwardsSlice(sdg, cfg.main.exit)))
  }

  test("recursive calls retain result-relevant parameters without retaining unused ones") {
    val (cfg, sdg) = build("""
      {
        def sum(n: Int, unused: Int): Int =
          if (n <= 0) 0 else n + sum(n - 1, unused);
        sum(4, 99)
      }
    """)
    val initial = calls(cfg.main).head
    val function = cfg.functions(initial.function)
    val recursive = calls(function).head

    assert(recursive.function eq initial.function)
    assert(summaryInputs(sdg, initial) == Set(actualInput(sdg, initial, 0)))
    assert(summaryInputs(sdg, recursive) == Set(actualInput(sdg, recursive, 0)))
    val slice = Sdg.backwardsSlice(sdg, cfg.main.exit)
    assert(Set[Node](initial, recursive, function.exit).subsetOf(slice))
    assert(!slice.contains(actualInput(sdg, initial, 1)))
    assert(!slice.contains(actualInput(sdg, recursive, 1)))
  }

  test("recursive summaries include parameters that affect the result only in a later invocation") {
    val (cfg, sdg) = build("""
      {
        def rotate(n: Int, first: Int, second: Int): Int =
          if (n <= 0) first else rotate(n - 1, second, first);
        rotate(3, 10, 20)
      }
    """)
    val initial = calls(cfg.main).head
    val recursive = calls(cfg.functions(initial.function)).head

    // second never appears in a returned arithmetic expression or a branch condition.
    // It still affects the result when a recursive invocation receives it as first.
    // Computing summaries from only intraprocedural paths misses this dependency.
    List(initial, recursive).foreach { call =>
      val expected = call.arguments.indices.map(i => actualInput(sdg, call, i): Node).toSet
      assert(summaryInputs(sdg, call) == expected)
    }
  }

  test("mutually recursive functions propagate summaries around the call cycle") {
    val (cfg, sdg) = build("""
      {
        def even(n: Int): Boolean = if (n == 0) true else odd(n - 1);
        def odd(n: Int): Boolean = if (n == 0) false else even(n - 1);
        even(4)
      }
    """)
    val initial = calls(cfg.main).head
    val evenGraph = cfg.functions(initial.function)
    val oddCall = calls(evenGraph).head
    val oddGraph = cfg.functions(oddCall.function)
    val evenCall = calls(oddGraph).head

    assert(evenCall.function eq initial.function)
    List(initial, oddCall, evenCall).foreach { call =>
      assert(summaryInputs(sdg, call) == Set(actualInput(sdg, call, 0)))
    }
    val slice = Sdg.backwardsSlice(sdg, cfg.main.exit)
    assert(Set[Node](evenGraph.exit, oddGraph.exit, oddCall, evenCall).subsetOf(slice))
  }

  test("a function's write reaches a caller read even when the function result is discarded") {
    val (cfg, sdg) = build(
      "{ var x = 0; def store(value: Int): Unit = { x = value; () }; store(5); x }"
    )
    val call = calls(cfg.main).head
    val function = cfg.functions(call.function)
    val valueParameter = cfg.funBodies(call.function).parameters.head
    val write = node(function, AssignmentExp("x", VarExp(valueParameter)))

    assert(edges(sdg).exists {
      case edge: Pdg.DataflowEdge => (edge.from eq write) && (edge.to eq cfg.main.exit)
      case _ => false
    }, "The captured write must affect the caller's final read, independently of the Unit return")
    val slice = Sdg.backwardsSlice(sdg, cfg.main.exit)
    assert(Set[Node](call, write, actualInput(sdg, call, 0)).subsetOf(slice))
  }

  test("captured reads receive definitions reaching calls rather than an overwritten initializer") {
    val (cfg, sdg) = build(
      "{ var x = 0; def read(): Int = x; x = 1; read(); x = 2; read() }"
    )
    val call = calls(cfg.main).head
    val functionReturn = cfg.functions(call.function).exit
    val incomingDefinitions = edges(sdg).collect {
      case edge: Pdg.DataflowEdge if edge.to eq functionReturn => edge.from
    }

    // One shared callee graph conservatively merges values from both call sites.
    assert(incomingDefinitions == Set(
      node(cfg.main, AssignmentExp("x", IntLit(1))),
      node(cfg.main, AssignmentExp("x", IntLit(2)))
    ))
  }

  test("shadowed function names retain distinct call targets and return dependencies") {
    val (cfg, sdg) = build("""
      {
        def f(x: Int): Int = x;
        { def f(x: Int): Int = x + 1; f(10) };
        f(20)
      }
    """)
    val invocations = calls(cfg.main)
    assert(invocations.size == 2)
    val inner = invocations.head
    val outer = invocations.last
    assert(inner.function.name == outer.function.name)
    assert(inner.function ne outer.function)
    val returnEdges = edges(sdg).collect { case Sdg.ReturnEdge(from, to) => (from, to) }
    assert(returnEdges == Set(
      cfg.functions(inner.function).exit -> inner.after,
      cfg.functions(outer.function).exit -> outer.after
    ))
    val slice = Sdg.backwardsSlice(sdg, cfg.main.exit)
    assert(slice.contains(cfg.functions(outer.function).exit))
    assert(!slice.contains(inner))
    assert(!slice.contains(cfg.functions(inner.function).exit))
  }

  test("every edge has indexed endpoints and matching predecessor and successor lookups") {
    val (_, sdg, _) = callsFixture()
    val nodes = sdg.nodes.toSet
    val outgoing = edges(sdg)
    val incoming = sdg.pred.values.flatten.toSet

    assert(sdg.nodes.size == nodes.size, "A node identity should appear only once in the SDG")
    assert(outgoing == incoming)
    sdg.succ.foreach { case (source, outgoingEdges) =>
      assert(nodes.contains(source))
      outgoingEdges.foreach { edge =>
        assert(edge.from eq source)
        assert(nodes.contains(edge.to))
        assert(sdg.pred.getOrElse(edge.to, Set.empty).contains(edge))
      }
    }
    sdg.pred.foreach { case (target, incomingEdges) =>
      assert(nodes.contains(target))
      incomingEdges.foreach { edge =>
        assert(edge.to eq target)
        assert(sdg.succ.getOrElse(edge.from, Set.empty).contains(edge))
      }
    }
  }
}
