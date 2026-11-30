package miniscala

import miniscala.Ast.*
import miniscala.parser.Parser
import org.scalatest.funsuite.AnyFunSuite


class PdgTest extends AnyFunSuite {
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
}
