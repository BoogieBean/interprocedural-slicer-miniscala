package miniscala

import miniscala.Ast.{AssignmentExp, AstNode, Exp, VarExp}
import miniscala.Ast2Cfg.{AfterCallNode, CallNode, Cfgs, Node}
import miniscala.Pdg.{Edge, Pdg, ControlflowEdge}

/**
 * System dependence graph of MiniScala programs.
 */
object Sdg {

  case class CallEdge(from: Node, to: Node) extends Edge

  case class ReturnEdge(from: Node, to: Node) extends Edge

  class StartNode(val index: Int) extends Node {
    def astNode: AstNode = {
      Ast.getDummy
    }
  }

  class InNode(val astNode: AstNode, val index: Int) extends Node {
    def getInName: Ast.Id = {
      astNode match {
        case AssignmentExp(x, exp) => exp match {
          case VarExp(id) => id
          case _ => throw MiniScalaError("rhs of in node should be a VarExp")
        }
        case _ => throw MiniScalaError("InNode ast must be an assignment")
      }
    }
  }

  // not used for now
  class OutNode(val index: Int) extends Node {
    def astNode: AstNode = {
      Ast.getDummy
    }
  }

  class Sdg(
             val nodes: List[Node],
             val mainPdg: Pdg,
             val pdgs: Map[Ir.FunctionId, Pdg],
             val succ: Map[Node, Set[Edge]],
             val pred: Map[Node, Set[Edge]],
             val program: Exp
           )

  var used = Set.empty[Ast.Id]
  var nextName = 0

  private def fresh_in(base: String): String = { // for creating temp variables
    var name = ""
    if (name.isEmpty || used.contains(name)) {
      name = base + "_in"
    }
    used += name
    name
  }

  // TODO: fix node indices or just delete them
  // TODO: add dataflow and declaration edges across the different PDGs (bcs side-effects are allowed)
  def apply(cfg: Cfgs): Sdg = {
    // Merge the successor/predecessor maps, taking union of the set of edges
    def merge(a: Map[Node, Set[Edge]], b: Map[Node, Set[Edge]]): Map[Node, Set[Edge]] =
      b.foldLeft(a) { case (acc, (node, edges)) =>
        acc.updated(node, acc.getOrElse(node, Set.empty[Edge]) ++ edges)
      }

    var succ = Map.empty[Node, Set[Edge]]
    var pred = Map.empty[Node, Set[Edge]]
    var edges = List.empty[Edge]

    def addEdge(edge: Edge): Unit = {
      edges = edge :: edges
      succ = succ.updated(edge.from, succ.getOrElse(edge.from, Set.empty[Edge]) + edge)
      pred = pred.updated(edge.to, pred.getOrElse(edge.to, Set.empty[Edge]) + edge)
    }

    val main = cfg.main
    val mainPdg = Pdg.apply(main)
    val funPdgMap = cfg.functions.toList.map((funId, graph) => (funId, Pdg.apply(graph))).toMap
    val funPdgs = funPdgMap.map((_, pdg) => pdg).toList

    // Control flow from main start node to its pdg nodes
    val mainStartNode = StartNode(-1)
    mainPdg.nodes.foreach(n => addEdge(ControlflowEdge(mainStartNode, n)))

    // Create parameter in-nodes and function start-nodes for all functions
    var startNodeMap = Map.empty[Ir.FunctionId, StartNode]
    var inNodes = Map.empty[Ir.FunctionId, List[InNode]]
    for (b <- cfg.funBodies.toList.map((id, body) => body)) {
      val funId = b.id
      val params = b.parameters

      inNodes = inNodes.updated(funId, List.empty[InNode])

      params.foreach(p => {
        val name = fresh_in(p)
        val assignment = Ast.AssignmentExp(p, VarExp(name))
        val inNode = new InNode(assignment, -1)
        inNodes = inNodes.updated(funId, inNodes(funId) ++ List(inNode))
      })

      startNodeMap = startNodeMap.updated(funId, new StartNode(-1))
    }

    // Add control flow edges from function start node to all the nodes in its body
    for (funId <- cfg.functions.keys) {
      for (n <- funPdgMap(funId).nodes) {
        addEdge(ControlflowEdge(startNodeMap(funId), n))
      }
      inNodes(funId).foreach(in => addEdge(ControlflowEdge(startNodeMap(funId), in)))
    }

    // Add edges and nodes for each call and after-call node
    val pdgNodes = main.nodes ++ funPdgs.map(pdg => pdg.nodes).flatten()
    var callInNodes = Set.empty[InNode]

    for (n <- pdgNodes) {
      n match {
        case call: CallNode =>
          // Add call edge to the called function's start node
          addEdge(CallEdge(call, startNodeMap(call.function)))

          val functionInNodes = inNodes(call.function)

          for ((paramInNode, arg) <- functionInNodes.zip(call.arguments)) {
            // Add actual in nodes
            val assignment = AssignmentExp(paramInNode.getInName, arg)
            val callInNode = InNode(assignment, -1)
            callInNodes += callInNode

            // Control flow from the call node to its InNodes
            addEdge(ControlflowEdge(call, callInNode))

            // Add call edge from the argument InNode to the function's parameter InNode
            addEdge(CallEdge(callInNode, paramInNode))
          }
        case afterCall: AfterCallNode =>
          // Add edge from the function's out node to the call's out node
          val returnNode = cfg.functions(afterCall.call.function).exit
          addEdge(ReturnEdge(returnNode, afterCall))

          // Control edge from the call node to its out node
          addEdge(ControlflowEdge(afterCall.call, afterCall))
        case _ =>
      }
    }

    // Construct the final SDG
    val allNodes =
      pdgNodes ++
        startNodeMap.toList.map((_, n) => n) ++
        inNodes.toList.map((_, l) => l).flatten() ++
        callInNodes.toList ++
        List(mainStartNode)
    val pdgs = mainPdg :: funPdgs
    val successors = pdgs.foldLeft(succ)((acc, pdg) => merge(acc, pdg.succ))
    val predecessors = pdgs.foldLeft(pred)((acc, pdg) => merge(acc, pdg.pred))

    new Sdg(allNodes, mainPdg, funPdgMap, successors, predecessors, cfg.program)
  }
}