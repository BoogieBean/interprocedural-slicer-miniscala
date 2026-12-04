package miniscala

import miniscala.Ast.{AstNode, Exp}
import miniscala.Ir.{Simple, Branch, Call, Return}

/**
 * Control-flow graph of MiniScala programs, using the intermediate representation given by Ir.scala
 * Use Cfg2Dot.scala to visualize a control-flow graph
 */
object Cfg {

  /**
   * Abstract definition of a node in the CFG.
   */
  abstract class Node {
    /**
     * The ast node that this cfg node contains
     */
    def astNode: AstNode

    /**
     * The ast node (from the original program) that this cfg node was created from
     */
    def origin: AstNode

    /**
     * The expression that this node is the value of.
     * A value-only step; keeping its source container alone does not require it.
     */
    def valueOf: Option[Exp] = None

  }

  class StatementNode(val astNode: AstNode, val origin: AstNode,
                      override val valueOf: Option[Exp] = None) extends Node {
    override def toString: String = "statement"
  }

  // The local edge to `after` summarizes execution of the callee.
  // The function identity maps to its separate graph in Cfgs.functions.
  class CallNode(val function: Ir.FunctionId,
                 val arguments: List[Exp],
                 val result: Ast.VarExp,
                 val origin: AstNode) extends Node {
    val astNode: Ast.CallExp = {
      val callee = Ast.VarExp(function.name).setPos(result.pos)
      Ast.CallExp(callee, arguments).setPos(result.pos)
    }

    val after: AfterCallNode = new AfterCallNode(this)
    
    override def toString: String = "call"

  }

  class AfterCallNode(val call: CallNode) extends Node {
    // The call expression supplies source metadata; this node binds its result.
    def astNode: Ast.CallExp = call.astNode
    
    def origin: AstNode = call.origin

    def result: Ast.VarExp = call.result

    override def toString: String = "after call"
  }

  class ReturnNode(val value: Exp, val origin: AstNode,
                   override val valueOf: Option[Exp] = None) extends Node {
    def astNode: Exp = value

    override def toString: String = "return"
  }

  /**
   * The control-flow graph of one function. The nodes are listed in the order of the statements.
   * The successors of a node are given by succ, and its predecessors by pred.
   */
  class Graph(
               val program: Exp,
               val nodes: List[Node],
               val succ: Map[Node, Set[Node]],
               val pred: Map[Node, Set[Node]],
               val entry: Node,
               val exit: Node,
               val branchTargets: Map[Node, (Node, Node)] // true target, false target
             )

  /**
   * Representation of an interprocedural CFG of a program.
   * @param main Intraprocedural graph of the main expression of the program (the top-level expression).
   * @param functions A map from function IDs to the intraprocedural graph of their body.
   * @param callEdges A set of all the call edges in the interprocedural CFG.
   * @param afterCallEdges A set of all the after-call edges in the interprocedural CFG.
   * @param program The AST representation of the original MiniScala program
   */
   class Cfgs(
               val main: Graph,
               val functions: Map[Ir.FunctionId, Graph],
               val funBodies: Map[Ir.FunctionId, Ir.FunctionBody],
               val callEdges: Set[(Node, Node)],
               val afterCallEdges: Set[(Node, Node)],
               val program: Exp
             )

  /**
   * Creates the intraprocedural graph for a function body or the main program expression.
   * @param program The function body or main program
   * @param steps The steps of the program, given by the IR
   * @return An intraprocedural Graph
   */
  def makeGraph(program: Exp, steps: List[Ir.Step]): Graph = {
    //Used for creating successor/predecessor maps
    def group(edges: List[(Node, Node)]): Map[Node, Set[Node]] =
      edges
        .groupMapReduce((n,succ) => n)((n,succ) => Set(succ))(_++_) //make map (n -> Set(succ)), i.e., nodes are mapped to a set of their successors
        .withDefaultValue(Set.empty[Node])

    var nodes = List.empty[Node]
    var edges = List.empty[(Node, Node)]
    var branchTargets = Map.empty[Node, (Node, Node)] // map from condition to the true and false branch

    def newNode(ast: AstNode, origin: AstNode, valueOf: Option[Exp] = None): Node = {
      val n = new StatementNode(ast, origin, valueOf)
      nodes = n :: nodes
      n
    }

    def addEdge(from: Node, to: Node): Unit = {
      edges = (from, to) :: edges
    }

    // Build cfg for these steps so execution continues at 'next'.
    // Return the first node to execute.
    def build(steps: List[Ir.Step], next: Node): Node =
      steps match {
        case Nil =>
          next

        case step :: rest =>
          // First build everything that follows this step.
          val continuation = build(rest, next)

          step match {
            case Simple(ast, origin, valueOf) =>
              val current = newNode(ast, origin, valueOf)
              addEdge(current, continuation)
              current

            case Branch(condition, thenSteps, elseSteps, doBranch, origin) =>
              val condNode = newNode(condition, origin)

              // Loop bodies return to the condition; if branches continue after the if.
              val thenAfter = if (elseSteps.isEmpty) condNode else continuation
              val thenEntry = build(thenSteps, thenAfter)

              addEdge(condNode, thenEntry)

              val elseEntry = elseSteps match {
                case Some(v) =>
                  val elseEntryNode = build(v, continuation)
                  addEdge(condNode, elseEntryNode)
                  elseEntryNode
                case None =>
                  // no else branch; add the 'false' edge from the condition to the continuation
                  addEdge(condNode, continuation)
                  continuation
              }

              // Map the condition to the true and false paths: (cond -> (true node, false node)).
              branchTargets =
                branchTargets.updated(condNode, (thenEntry, elseEntry))

              // If it is a do-while, then we have to first execute the then-branch, otherwise check condition first
              if (doBranch) thenEntry else condNode

            case Call(function, arguments, result: Ast.VarExp, origin) =>
              val call = new CallNode(function, arguments, result, origin)
              nodes = call :: call.after :: nodes
              addEdge(call, call.after)
              addEdge(call.after, continuation)
              call

            case Call(_, _, result, _) => //result is not a variable readd
              throw MiniScalaError("Call result must be a variable", result.pos)

            case Return(_, origin, _) =>
              // Normalization emits one trailing Return, handled as the exit.
              throw MiniScalaError("Return must be the final step of a function", origin.pos)
          }
      }

    // Use the final result expression as the actual exit.
    // This also gives backward slicing a meaningful criterion.
    val exit = steps.lastOption match {
      case Some(Simple(result, origin, valueOf)) =>
        newNode(result, origin, valueOf)

      case Some(Return(value, origin, valueOf)) =>
        val resNode = new ReturnNode(value, origin, valueOf)
        nodes = resNode :: nodes
        resNode

      case _ =>
        throw new IllegalArgumentException(
          "Expected a final Simple result or Return"
        )
    }

    val entry = build(steps.init, exit)

    val succ = group(edges)
    val pred = group(edges.map { case (from, to) => (to, from) })

    Graph(
      program,
      nodes,
      succ,
      pred,
      entry,
      exit,
      branchTargets
    )
  }

  def apply(program: Exp): Cfgs = {
    val normalized = Ir.translate(program)

    val mainGraph = makeGraph(program, normalized.mainSteps)
    
    var funBodies = Map.empty[Ir.FunctionId, Ir.FunctionBody]

    val functionsGraphs = normalized.functions.map {
      body =>
        funBodies = funBodies.updated(body.id, body)
        body.id -> makeGraph(body.origin, body.steps)
    }.toMap

    var callEdges = Set.empty[(Node, Node)]
    var afterCallEdges = Set.empty[(Node, Node)]
    
    val allGraphs = mainGraph :: functionsGraphs.toList.map((funId, graph) => graph)

    // Add the call and after-call edges to the CFG
    for (graph <- allGraphs) {
      for (node <- graph.nodes) {
        node match {
          case callNode: CallNode =>
            val functionGraph = functionsGraphs.getOrElse(callNode.function, throw MiniScalaError(
              s"Unsupported call: '${callNode.function.name}' is not a directly declared function in scope",
              callNode.astNode.pos
            ))
            val callEdge = (callNode, functionGraph.entry)
            val afterCallEdge = (functionGraph.exit, callNode.after)

            callEdges += callEdge
            afterCallEdges += afterCallEdge
          case _ =>
        }
      }
    }
    
    Cfgs(mainGraph, functionsGraphs, funBodies, callEdges, afterCallEdges, program)
  }
}

  /*
{
  val x = 2;
  var y = 3;
  val z = {
    val a = 5 - x;
    var b = a + 3;
    b + 10;
  }
  z
}

{
  val x = 2;
  var y = 3;
  val a = 5 - x;
  var b = a + 3;
  val z = b + 10;
  z
}
*/
