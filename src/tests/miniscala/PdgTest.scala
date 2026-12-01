package miniscala

import miniscala.Ast.*
import miniscala.Ast2Cfg.{CallNode, Graph, Node}
import miniscala.parser.Parser
import org.scalatest.funsuite.AnyFunSuite


class PdgTest extends AnyFunSuite {
  private def node(graph: Graph, ast: AstNode): Node = {
    val matches = graph.nodes.filter(_.astNode == ast)
    assert(matches.size == 1, s"Expected one node for $ast, found ${matches.size}")
    matches.head
  }

  private def dataEdges(pdg: Pdg.Pdg): Set[(Node, Node)] =
    pdg.edges.collect { case edge: Pdg.DataflowEdge => (edge.from, edge.to) }.toSet

  private def controlEdges(pdg: Pdg.Pdg): Set[(Node, Node)] =
    pdg.edges.collect { case edge: Pdg.ControlflowEdge => (edge.from, edge.to) }.toSet

  test("data edges connect reaching definitions to reads and stop at reassignment") {
    val program = Parser.parse("{ var x = 1; x; x = 2; x }")
    val cfg = Ast2Cfg(program).main
    val pdg = Pdg(cfg)
    val declaration = cfg.nodes.head
    val reads = cfg.nodes.filter(_.astNode == VarExp("x"))
    val assignment = cfg.nodes.find(_.astNode == AssignmentExp("x", IntLit(2))).get
    val dataEdges = pdg.edges.collect {
      case edge: Pdg.DataflowEdge => (edge.from, edge.to)
    }.toSet

    // Keep the two identical variable reads distinct by their CFG node identities.
    assert(reads.size == 2)
    // The initial value reaches only the first read; the new value reaches only the final read.
    assert(dataEdges == Set(declaration -> reads.head, assignment -> reads.last))
    // Sequential execution alone creates no control dependencies.
    assert(!pdg.edges.exists(_.isInstanceOf[Pdg.ControlflowEdge]))
  }

  test("both branch definitions reach the join and branch bodies depend on the condition") {
    val condition = VarExp("condition")
    val yes = AssignmentExp("x", IntLit(1))
    val no = AssignmentExp("x", IntLit(2))
    val result = VarExp("x")
    // Build the branch directly so the test focuses on PDG edges rather than IR temporaries.
    val cfg = Ast2Cfg.makeGraph(result, List(
      Ir.Branch(condition, List(Ir.Simple(yes, yes)),
        Some(List(Ir.Simple(no, no))), doBranch = false),
      Ir.Simple(result, result)
    ))
    val pdg = Pdg(cfg)
    val yesNode = cfg.nodes.find(_.astNode == yes).get
    val noNode = cfg.nodes.find(_.astNode == no).get
    val dataEdges = pdg.edges.collect {
      case edge: Pdg.DataflowEdge => (edge.from, edge.to)
    }.toSet
    val controlEdges = pdg.edges.collect {
      case edge: Pdg.ControlflowEdge => (edge.from, edge.to)
    }.toSet

    // Either assignment can provide the value read after the branches rejoin.
    assert(dataEdges == Set(yesNode -> cfg.exit, noNode -> cfg.exit))
    // The condition controls the branch bodies, but not the result that executes on both paths.
    assert(controlEdges == Set(cfg.entry -> yesNode, cfg.entry -> noNode))
  }

  test("a loop condition controls its body but not the continuation") {
    val condition = VarExp("condition")
    val body = IntLit(1)
    val result = IntLit(2)
    val cfg = Ast2Cfg.makeGraph(result, List(
      Ir.Branch(condition, List(Ir.Simple(body, body)), None, doBranch = false),
      Ir.Simple(result, result)
    ))
    val pdg = Pdg(cfg)
    val bodyNode = cfg.nodes.find(_.astNode == body).get
    val controlEdges = pdg.edges.collect {
      case edge: Pdg.ControlflowEdge => (edge.from, edge.to)
    }.toSet

    // Only the body depends on the loop decision; the PDG omits self-control edges.
    assert(controlEdges == Set(cfg.entry -> bodyNode))
    // Literal expressions and a condition with no local definition create no data edges.
    assert(!pdg.edges.exists(_.isInstanceOf[Pdg.DataflowEdge]))
  }

  test("declaration edges connect mutable declarations to every assignment of that variable") {
    val program = Parser.parse("{ val unused = 3; var x = 0; var y = 0; x = 1; x = 2; y = 4; x }")
    val cfg = Ast2Cfg(program).main
    val pdg = Pdg(cfg)
    val xDeclaration = cfg.nodes.find(_.astNode == VarDecl("x", None, IntLit(0))).get
    val yDeclaration = cfg.nodes.find(_.astNode == VarDecl("y", None, IntLit(0))).get
    val firstX = cfg.nodes.find(_.astNode == AssignmentExp("x", IntLit(1))).get
    val secondX = cfg.nodes.find(_.astNode == AssignmentExp("x", IntLit(2))).get
    val assignY = cfg.nodes.find(_.astNode == AssignmentExp("y", IntLit(4))).get
    val declarationEdges = pdg.edges.collect {
      case edge: Pdg.DeclarationEdge => (edge.from, edge.to)
    }.toSet

    // Each write needs its own variable's declaration, even when its previous value is unused.
    // The exact set also excludes edges from the immutable val or to the final variable read.
    assert(declarationEdges == Set(
      xDeclaration -> firstX, xDeclaration -> secondX, yDeclaration -> assignY
    ))
    // Every edge must be available through its source's successor lookup.
    assert(pdg.edges.forall(edge => pdg.succ.getOrElse(edge.from, Set.empty).contains(edge)))
    // Every edge must also be available through its destination's predecessor lookup.
    assert(pdg.edges.forall(edge => pdg.pred.getOrElse(edge.to, Set.empty).contains(edge)))
  }

  test("a literal-only program has no dependencies and slices to its single node") {
    val cfg = Ast2Cfg(Parser.parse("42")).main
    val pdg = Pdg(cfg)

    assert(pdg.nodes == List(cfg.exit))
    assert(pdg.entry eq pdg.exit)
    assert(pdg.edges.isEmpty)
    assert(Pdg.backwardSlice(pdg, cfg.exit) == Set(cfg.exit))
    assert(Pdg.postdominate(cfg.nodes, cfg.exit, cfg.succ) == Map(cfg.exit -> Set(cfg.exit)))
  }

  test("a definition before an if reaches the join when only one branch overwrites it") {
    val cfg = Ast2Cfg(Parser.parse(
      "{ val enabled = true; var x = 0; if (enabled) { x = 1 } else (); x }"
    )).main
    val pdg = Pdg(cfg)
    val initial = node(cfg, VarDecl("x", None, IntLit(0)))
    val write = node(cfg, AssignmentExp("x", IntLit(1)))
    val condition = node(cfg, VarExp("enabled"))

    // The true path supplies 1, while the false path preserves the initial value.
    assert(dataEdges(pdg).filter(_._2 eq cfg.exit) == Set(initial -> cfg.exit, write -> cfg.exit))
    assert(controlEdges(pdg).contains(condition -> write))
    assert(!controlEdges(pdg).exists(_._2 eq cfg.exit))
  }

  test("an unconditional overwrite after an if removes both branch values from the slice") {
    val cfg = Ast2Cfg(Parser.parse(
      "{ val enabled = true; var x = 0; if (enabled) { x = 1 } else { x = 2 }; x = 3; x }"
    )).main
    val pdg = Pdg(cfg)
    val declaration = node(cfg, VarDecl("x", None, IntLit(0)))
    val finalWrite = node(cfg, AssignmentExp("x", IntLit(3)))

    assert(dataEdges(pdg).filter(_._2 eq cfg.exit) == Set(finalWrite -> cfg.exit))
    // Retain the mutable binding, but neither the dead branch nor its condition.
    assert(Pdg.backwardSlice(pdg, cfg.exit) == Set(declaration, finalWrite, cfg.exit))
  }

  test("while preserves the zero-iteration value and the update's loop-carried dependencies") {
    val cfg = Ast2Cfg(Parser.parse("{ var x = 0; while (x < 3) { x = x + 1 }; x }")).main
    val pdg = Pdg(cfg)
    val initial = node(cfg, VarDecl("x", None, IntLit(0)))
    val condition = node(cfg, BinOpExp(VarExp("x"), LessThanBinOp(), IntLit(3)))
    val update = node(cfg, AssignmentExp("x", BinOpExp(VarExp("x"), PlusBinOp(), IntLit(1))))

    // The update reads before it writes, including the value from a previous iteration.
    assert(dataEdges(pdg) == Set(
      initial -> condition, initial -> update, initial -> cfg.exit,
      update -> condition, update -> update, update -> cfg.exit
    ))
    // Traversal must terminate even with the update's self-edge and the control/data cycle.
    assert(Pdg.backwardSlice(pdg, cfg.exit) == Set(initial, condition, update, cfg.exit))
  }

  test("a do-while overwrite kills the initial value because the body executes at least once") {
    val cfg = Ast2Cfg(Parser.parse("{ var x = 0; do { x = 7 } while (x < 3); x }")).main
    val pdg = Pdg(cfg)
    val initial = node(cfg, VarDecl("x", None, IntLit(0)))
    val write = node(cfg, AssignmentExp("x", IntLit(7)))
    val condition = node(cfg, BinOpExp(VarExp("x"), LessThanBinOp(), IntLit(3)))

    assert(dataEdges(pdg) == Set(write -> condition, write -> cfg.exit))
    assert(!dataEdges(pdg).exists(_._1 eq initial))
    // The declaration still matters for executability even though its value is dead.
    assert(Pdg.backwardSlice(pdg, cfg.exit).contains(initial))
  }

  test("nested branches have direct control dependencies rather than all transitive ones") {
    val first = AssignmentExp("x", IntLit(1))
    val second = AssignmentExp("x", IntLit(2))
    val third = AssignmentExp("x", IntLit(3))
    val result = VarExp("x")
    val inner = Ir.Branch(VarExp("inner"), List(Ir.Simple(first, first)),
      Some(List(Ir.Simple(second, second))), doBranch = false)
    val cfg = Ast2Cfg.makeGraph(result, List(
      Ir.Branch(VarExp("outer"), List(inner),
        Some(List(Ir.Simple(third, third))), doBranch = false),
      Ir.Simple(result, result)
    ))
    val pdg = Pdg(cfg)
    val outerCondition = node(cfg, VarExp("outer"))
    val innerCondition = node(cfg, VarExp("inner"))
    val firstNode = node(cfg, first)
    val secondNode = node(cfg, second)
    val thirdNode = node(cfg, third)

    assert(controlEdges(pdg) == Set(
      outerCondition -> innerCondition, outerCondition -> thirdNode,
      innerCondition -> firstNode, innerCondition -> secondNode
    ))
    assert(dataEdges(pdg) == Set(firstNode -> cfg.exit, secondNode -> cfg.exit, thirdNode -> cfg.exit))
  }

  test("shadowed mutable variables do not share data or declaration dependencies") {
    val cfg = Ast2Cfg(Parser.parse("{ var x = 1; { var x = 2; x = 3; x }; x }")).main
    val pdg = Pdg(cfg)
    val outer = node(cfg, VarDecl("x", None, IntLit(1)))
    val innerDeclarations = cfg.nodes.filter(_.astNode match {
      case VarDecl(_, _, IntLit(2)) => true
      case _ => false
    })
    assert(innerDeclarations.size == 1)
    val inner = innerDeclarations.head
    val innerName = inner.astNode.asInstanceOf[VarDecl].x
    assert(innerName != "x")
    val innerWrite = node(cfg, AssignmentExp(innerName, IntLit(3)))
    val innerRead = node(cfg, VarExp(innerName))
    val declarationEdges = pdg.edges.collect {
      case edge: Pdg.DeclarationEdge => (edge.from, edge.to)
    }.toSet

    assert(dataEdges(pdg) == Set(outer -> cfg.exit, innerWrite -> innerRead))
    assert(declarationEdges == Set(inner -> innerWrite))
    assert(Pdg.backwardSlice(pdg, cfg.exit) == Set(outer, cfg.exit))
  }

  test("slicing a reassignment keeps the declaration and its initializer dependencies") {
    val cfg = Ast2Cfg(Parser.parse(
      "{ val seed = 99; val unrelated = 10; var x = seed; x = 4; x }"
    )).main
    val pdg = Pdg(cfg)
    val seed = node(cfg, ValDecl("seed", None, IntLit(99)))
    val declaration = node(cfg, VarDecl("x", None, VarExp("seed")))
    val write = node(cfg, AssignmentExp("x", IntLit(4)))

    assert(dataEdges(pdg).filter(_._2 eq cfg.exit) == Set(write -> cfg.exit))
    // The overwritten initializer is still evaluated by the retained declaration.
    assert(Pdg.backwardSlice(pdg, cfg.exit) == Set(seed, declaration, write, cfg.exit))
  }

  test("a saved binary operand depends on the value before the other operand overwrites it") {
    val cfg = Ast2Cfg(Parser.parse("{ var x = 1; x + { x = 2; x } }")).main
    val pdg = Pdg(cfg)
    val initial = node(cfg, VarDecl("x", None, IntLit(1)))
    val write = node(cfg, AssignmentExp("x", IntLit(2)))
    val savedValues = cfg.nodes.filter(_.astNode match {
      case ValDecl(_, _, VarExp("x")) => true
      case _ => false
    })
    assert(savedValues.size == 1)
    val saved = savedValues.head

    // The sum uses both versions of x, through distinct reaching definitions.
    assert(dataEdges(pdg) == Set(initial -> saved, saved -> cfg.exit, write -> cfg.exit))
    assert(Pdg.backwardSlice(pdg, cfg.exit) == Set(initial, saved, write, cfg.exit))
  }

  for (operator <- List("&&", "||")) {
    test(s"$operator makes right-hand writes control dependent and preserves the skipped-path value") {
      val cfg = Ast2Cfg(Parser.parse(
        s"{ val enabled = true; var x = 0; enabled $operator { x = 1; false }; x }"
      )).main
      val pdg = Pdg(cfg)
      val flag = node(cfg, ValDecl("enabled", None, BoolLit(true)))
      val initial = node(cfg, VarDecl("x", None, IntLit(0)))
      val condition = node(cfg, VarExp("enabled"))
      val write = node(cfg, AssignmentExp("x", IntLit(1)))

      // Static slicing considers both outcomes, independently of the flag's literal initializer.
      assert(dataEdges(pdg).filter(_._2 eq cfg.exit) == Set(initial -> cfg.exit, write -> cfg.exit))
      assert(dataEdges(pdg).contains(flag -> condition))
      assert(controlEdges(pdg).contains(condition -> write))
      assert(Pdg.backwardSlice(pdg, cfg.exit) == Set(flag, initial, condition, write, cfg.exit))
    }
  }

  test("each call result is defined by its own after-call node and reaches only its own binding") {
    val cfg = Ast2Cfg(Parser.parse(
      "{ def identity(p: Int): Int = p; { val first = identity(1); val second = identity(2); first + second } }"
    )).main
    val pdg = Pdg(cfg)
    val calls = cfg.nodes.collect { case call: CallNode => call }
    assert(calls.size == 2)
    assert(calls.head.result.x != calls.last.result.x)
    val first = node(cfg, ValDecl("first", None, calls.head.result))
    val second = node(cfg, ValDecl("second", None, calls.last.result))

    calls.foreach { call =>
      assert(Pdg.defines(call).isEmpty)
      assert(Pdg.defines(call.after) == Set(call.result.x))
    }
    val resultEdges = dataEdges(pdg).filter { case (from, _) => calls.exists(_.after eq from) }
    assert(resultEdges == Set(calls.head.after -> first, calls.last.after -> second))
    assert(dataEdges(pdg).contains(first -> cfg.exit))
    assert(dataEdges(pdg).contains(second -> cfg.exit))
  }

  test("after-call source metadata must not make the result binding read the arguments again") {
    val call = new CallNode(new Ir.FunctionId("identity"), List(VarExp("argument")),
      VarExp("result"), Ast.getDummy, 0)

    assert(Pdg.references(call).contains("argument"))
    // The CallExp on the after-call node provides source metadata; argument evaluation is over.
    assert(Pdg.references(call.after).isEmpty,
      "Binding a returned value must not introduce another read of the call arguments")
  }

  test("slicing an intermediate read excludes later writes and unrelated computations") {
    val cfg = Ast2Cfg(Parser.parse(
      "{ val seed = 5; var x = seed; var noise = 0; x = x + 1; x; noise = 9; x = 20; x }"
    )).main
    val pdg = Pdg(cfg)
    val seed = node(cfg, ValDecl("seed", None, IntLit(5)))
    val declaration = node(cfg, VarDecl("x", None, VarExp("seed")))
    val update = node(cfg, AssignmentExp("x", BinOpExp(VarExp("x"), PlusBinOp(), IntLit(1))))
    val reads = cfg.nodes.filter(_.astNode == VarExp("x"))
    assert(reads.size == 2)
    val criterion = reads.head

    assert(Pdg.backwardSlice(pdg, criterion) == Set(seed, declaration, update, criterion))
    assert(!Pdg.backwardSlice(pdg, criterion).contains(cfg.exit))
  }

  test("diamond postdominators contain the join but not the alternative branch") {
    val yes = IntLit(10)
    val no = IntLit(20)
    val result = IntLit(30)
    val cfg = Ast2Cfg.makeGraph(result, List(
      Ir.Branch(VarExp("condition"), List(Ir.Simple(yes, yes)),
        Some(List(Ir.Simple(no, no))), doBranch = false),
      Ir.Simple(result, result)
    ))
    val yesNode = node(cfg, yes)
    val noNode = node(cfg, no)

    assert(Pdg.postdominate(cfg.nodes, cfg.exit, cfg.succ) == Map(
      cfg.entry -> Set(cfg.entry, cfg.exit),
      yesNode -> Set(yesNode, cfg.exit),
      noNode -> Set(noNode, cfg.exit),
      cfg.exit -> Set(cfg.exit)
    ))
  }

  test("loop postdominators converge without treating the optional body as mandatory") {
    val body = IntLit(1)
    val result = IntLit(2)
    val cfg = Ast2Cfg.makeGraph(result, List(
      Ir.Branch(VarExp("again"), List(Ir.Simple(body, body)), None, doBranch = false),
      Ir.Simple(result, result)
    ))
    val bodyNode = node(cfg, body)

    assert(Pdg.postdominate(cfg.nodes, cfg.exit, cfg.succ) == Map(
      cfg.entry -> Set(cfg.entry, cfg.exit),
      bodyNode -> Set(bodyNode, cfg.entry, cfg.exit),
      cfg.exit -> Set(cfg.exit)
    ))
  }
}
