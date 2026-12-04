package miniscala

import miniscala.Ast.{Exp, Id}
import miniscala.Cfg.{AfterCallNode, CallNode, Graph, Node}
import miniscala.Vars.{declaredVars, freeVars}

/**
 * Program dependence graph of MiniScala programs.
 */
object Pdg {

  /**
   * A dependency edge between two nodes in the PDG.
   */
  abstract class Edge {
    def from: Node
    def to: Node
  }

  /**
   * An edge representing a dataflow dependence from the 'from' node to the 'to' node
   */
  class DataflowEdge(val from: Node, val to: Node) extends Edge

  /**
   * An edge representing a controlflow dependence from the 'from' node to the 'to' node
   */
  class ControlflowEdge(val from: Node, val to: Node) extends Edge

  /**
   * An edge representing a declaration dependence from the 'from' node to the 'to' node
   */
  class DeclarationEdge(val from: Node, val to: Node) extends Edge

  /**
   * The full PDG of a MiniScala program
   * @param nodes List of all nodes
   * @param edges List of all edges
   * @param succ Maps a node to all the edges where it is the 'from' node
   * @param pred Maps a node to all the edges where it is the 'to' node
   * @param program The AST of the original program
   */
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
      case Ast.CallExp(_, _) => 
        v match {
          case ac: AfterCallNode => 
            Set(ac.result.x)
          case _ => Set.empty[Id]
        }
      case _ => Set.empty[Id]
    }

  /**
   * Creates a set of all variables that are referenced in a CFG node
   *
   * @param v a CFG node
   * @return a set of all vars referenced in v
   */
  def references(v: Node): Set[Id] =
    v match {
      case afterCallNode: AfterCallNode => Set.empty
      case _ => v.astNode match {
        case Ast.AssignmentExp(_, rhs) => freeVars(rhs)
        case exp: Ast.Exp => freeVars(exp)
        case decl: Ast.Decl => freeVars(decl)
        case _ => Set.empty[Id]
      }
    }

  /**
   * Creates a set of all nodes that are declaration dependent on 'u'
   * @param u Declaration node
   * @param nodes All nodes in the graph
   * @return Set of nodes that are declaration dependent on 'u'
   */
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
      val dependent = (defs & references(v)).nonEmpty // def(u) \cap ref(v) != Ø, dataflow dependence from u to v

      if (dependent) {
        d = d + v
      }

      // def(w) != def(u), keep on exploring path
      if (remainingDefs.nonEmpty) {
        val nextAcc = if (dependent) acc + v else acc

        d = d ++ dataflowTo(
          v, remainingDefs, succ, nextAcc, visited + u
        )
      }
    }

    d
  }

  /**
   * Computes every postdominator set by iteration until no set changes (fixed point computation).
   * PD(u) = {u} ∪ (intersection of PD(v) for every successor v).
   * Assumes a single exit reachable from every node in the CFG.
   * @return A map from each node u to PD(u), including u itself.
   */
  def postdominate(nodes: List[Node],
                   exit: Node,
                   succ: Map[Node, Set[Node]]): Map[Node, Set[Node]] = {
    val allNodes = nodes.toSet
    var pd = nodes.map { n =>
      n -> (if (n eq exit) Set(exit) else allNodes)
    }.toMap
    var changed = true

    while (changed) {
      // Read the previous map throughout this pass, then replace it as a whole.
      val updated = nodes.map { u =>
        val next = if (u eq exit) {
          Set(exit)
        } else { // if we are not at the exit node, update the PD map
          val successorSets = succ.getOrElse(u, Set.empty[Node]).toList.map(v => pd(v)) // PD(v) for every successor v
          val common = successorSets match { // (intersection of PD(v) for every successor v)
            case Nil => Set.empty[Node]
            case first :: rest =>
              rest.foldLeft(first)((acc, set) => acc intersect set)
          }
          common + u
        }
        u -> next // update PD(u)
      }.toMap

      // Check if anything changed
      changed = updated != pd
      pd = updated
    }

    pd
  }

  /**
   * Finds nodes control dependent on p using the precomputed postdominator map.
   */
  def controlflowTo(p: Node,
                    succ: Map[Node, Set[Node]],
                    pd: Map[Node, Set[Node]]): Set[Node] = {
    var c: Set[Node] = Set.empty[Node]
    val pdP = pd(p)

    for (s <- succ.getOrElse(p, Set.empty[Node])) {
      val pdS = pd(s)

      for (q <- pdS) {
        // Exclude strict postdominators; a loop can control its own re-execution.
        if ((q eq p) || !pdP.contains(q))
          c = c + q
      }
    }

    c
  }

  /**
   * Construct the PDG of a MiniScala program from its CFG.
   * @param cfg a single Graph for the main program
   * @return the PDG graph
   */
  def apply(cfg: Graph): Pdg = {
    val nodes = cfg.nodes
    val pd = postdominate(nodes, cfg.exit, cfg.succ)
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

      // Dataflow edges
      val dataDependent = dataflowTo(n, defines(n), cfg.succ, Set.empty[Node])
      dataDependent.foreach(u => {
        val dataFlowEdge = DataflowEdge(n, u)
        addEdge(dataFlowEdge)
      })

      // Controlflow edges
      val controlDependent = controlflowTo(n, cfg.succ, pd)
      controlDependent.foreach(u => {
        if (n != u)
          val controlFlowEdge = ControlflowEdge(n, u)
          addEdge(controlFlowEdge)
      })
    })

    new Pdg(nodes, edges, succ, pred, cfg.program)
  }

  def backwardSlice(pdg: Pdg, criterion: Node): Set[Node] = {
    var visited = Set.empty[Node]
    val pending = scala.collection.mutable.Queue.empty[Node]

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
