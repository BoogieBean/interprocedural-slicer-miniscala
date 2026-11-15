package miniscala

import miniscala.Ast.{Exp, Id}
import miniscala.Ast2Cfg.{Graph, Node}
import miniscala.Vars.{declaredVars, freeVars}

/**
 * Program dependence graph of MiniScala programs.
 */
object Pdg {

  /**
   * An edge between to nodes in the PDG.
   */
  sealed abstract class Edge {
    def from: Node
    def to: Node
  }

  /**
   * An edge representing a dataflow dependence from the 'from' node to the 'to' node
   * @param from from node
   * @param to to node
   */
  class DataflowEdge(val from: Node, val to: Node) extends Edge

  class DeclarationEdge(val from: Node, val to: Node) extends Edge

  class Pdg(val nodes: List[Node], val edges: List[Edge], val succ: Map[Node, Set[Edge]], val pred: Map[Node, Set[Edge]], val program: Exp) {
    /**
     * Where execution begins. It can have predecessors, since a loop jumps back to it.
     */
    def entry: Node = nodes.head

    /**
     * Where the function returns its result: the last instruction, which is always a return.
     */
    def exit: Node = nodes.last
  }

  /**
   * Creates a set of all variables that are defined in a CFG node
   * @param v a CFG node
   * @return a set of all vars defined in v
   */
  def defines(v: Node): Set[Id] =
    v.astNode match {
      case Ast.AssignmentExp(x, _) => Set(x)
      case decl: Ast.Decl => declaredVars(decl)
      case _ => Set.empty[Id]
    }

  /**
   * Creates a set of all variables that are referenced in a CFG node
   *
   * @param v a CFG node
   * @return a set of all vars referenced in v
   */
  def references(v: Node): Set[Id] =
    v.astNode match {
      case Ast.AssignmentExp(_, rhs) => freeVars(rhs)
      case exp: Ast.Exp => freeVars(exp)
      case decl: Ast.Decl => freeVars(decl)
      case _ => Set.empty[Id]
    }

  def declarationTo(u: Node, nodes: List[Node]): Set[Node] =
    u.astNode match {
      case Ast.VarDecl(id, _, _) =>
        nodes.filter(
          node => node.astNode match {
            case Ast.AssignmentExp(expId, _) => expId == id
            case _ => false
          }
        ).toSet
      case _ => Set.empty[Node]
    }

  /**
   * Given a starting node u and the variables it defines,
   * find the set of all nodes in the cfg that are dataflow dependent on u.
   * @param u the starting node
   * @param defs the variables defined by u
   * @param succ the map of successors of the CFG
   * @param acc accumulator to accumulate all dataflow dependent nodes
   * @param visited keep track of already visited nodes in the CFG
   * @return set of all nodes that are dataflow dependent on u
   */

  def dataflowTo(u: Node,
                 defs: Set[Id],
                 succ: Map[Node, Set[Node]],
                 acc: Set[Node],
                 visited: Set[Node] = Set.empty[Node]): Set[Node] = {
    if (visited.contains(u))
      return acc

    var d: Set[Node] = Set.empty[Node]

    for (v <- succ(u)) {
      val remainingDefs = defs -- defines(v)

      if ((defs & references(v)).nonEmpty) { // def(u) \cap ref(v) != Ø, add dataflow dependence from u to v
        d = d + v
        if (remainingDefs.nonEmpty) { // def(w) != def(u), keep on exploring path
          d = d ++ dataflowTo(
            v, remainingDefs, succ, acc + v, visited + u
          )
        }
      } else if (remainingDefs.nonEmpty) { //def(w) != def(u), keep on exploring path
        d = d ++ dataflowTo(
          v, remainingDefs, succ, acc, visited + u
        )
      }
    }

    d
  }

  /**
   * Construct the PDG of a MiniScala program from its CFG.
   * @param cfg a single Graph for the main program
   * @return the PDG graph
   */
  def construct(cfg: Graph): Pdg = {
    val nodes = cfg.nodes
    var succ = Map.empty[Node, Set[Edge]]
    var pred = Map.empty[Node, Set[Edge]]
    var edges = List.empty[Edge]

    def addEdge(edge: Edge): Unit = {
      edges = edge :: edges
      succ = succ.updated(edge.from, succ.getOrElse(edge.from, Set.empty[Edge]) + edge)
      pred = pred.updated(edge.to, pred.getOrElse(edge.to, Set.empty[Edge]) + edge)
    }

    nodes.foreach(n => {
      // Declarations edges
      val assignments = declarationTo(n, nodes)
      assignments.foreach(assignment =>
        val declarationEdge = DeclarationEdge(n, assignment)
        addEdge(declarationEdge)
      )

      val dependent = dataflowTo(n, defines(n), cfg.succ, Set.empty[Node])
      dependent.foreach(u => {
        val dataFlowEdge = DataflowEdge(n, u)
        addEdge(dataFlowEdge)
      })
    })

    Pdg(nodes, edges, succ, pred, cfg.program)
  }

  def backwardSlice(pdg: Pdg, criterion: Node): Set[Node] = {
    var visited = Set.empty[Node]
    var pending = scala.collection.mutable.Queue.empty[Node]

    pending.enqueue(criterion)

    while (pending.nonEmpty) {
      val currNode = pending.dequeue()

      if (! visited.contains(currNode)) {
        visited = visited + currNode

        for (edge <- pdg.pred.getOrElse(currNode, Set.empty[Edge])) {
          pending.enqueue(edge.from)
        }
      }
    }

    visited
  }
}
