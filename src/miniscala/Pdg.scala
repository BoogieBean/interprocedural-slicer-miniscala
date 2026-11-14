package miniscala

import miniscala.Ast.{AstNode, Id}
import miniscala.Cfg.{Graph, Node}
import miniscala.Ir.Var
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
   * @param from
   * @param to
   */
  class DataflowEdge(val from: Node, val to: Node) extends Edge

  class Pdg(nodes: List[Node], edges: List[Edge], succ: Map[Node, Set[Edge]], pred: Map[Node, Set[Edge]]) {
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
  def defines(v: Node): Set[Id] = {
    v.instr.ast match {
      case decl: Ast.Decl => declaredVars(decl)
      case _ => Set.empty[Id]
    }
  }

  /**
   * Creates a set of all variables that are referenced in a CFG node
   *
   * @param v a CFG node
   * @return a set of all vars referenced in v
   */
  def references(v: Node): Set[Id] = {
    v.instr.ast match {
      case exp: Ast.Exp => freeVars(exp)
      case decl: Ast.Decl => freeVars(decl)
      case _ => Set.empty[Id]
    }
  }



  /**
   * Construct the PDG of a MiniScala program from its CFG.
   * @param cfg a single Graph for the main program
   * @return the PDG graph
   */
  def construct(cfg: Graph): Pdg = {
    null
  }
}
