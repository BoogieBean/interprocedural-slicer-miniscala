package miniscala

import miniscala.Ast.{AssignmentExp, AstNode, Exp, VarExp}
import miniscala.Cfg.{AfterCallNode, CallNode, Cfgs, Node}
import miniscala.Pdg.{ControlflowEdge, DataflowEdge, DeclarationEdge, Edge, Pdg}

import scala.collection.mutable

/**
 * System dependence graph of MiniScala programs.
 */
object Sdg {

  case class CallEdge(from: Node, to: Node) extends Edge

  case class ReturnEdge(from: Node, to: Node) extends Edge

  case class SummaryEdge(from: Node, to: Node) extends Edge

  class StartNode(val astNode: AstNode, val origin: AstNode) extends Node

  class InNode(val astNode: AstNode, val origin: AstNode) extends Node {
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

  /**
   * The full SDG of a MiniScala program
   * @param nodes A list of all nodes
   * @param mainPdg the PDG of the main expression
   * @param pdgs A map from function id to its body's PDG
   * @param succ A map from a node to all edges where it is the 'from' node
   * @param pred A map from a node to all edges where it is the 'from' node
   * @param program The full AST of the original program
   */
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

  // for creating variable names for in nodes
  private def fresh_in(base: String): String = {
    var name = base + "_in"
    var uniqueName = name
    while (used.contains(uniqueName)) {
      uniqueName = name + nextName
      nextName += 1
    }
    used += uniqueName
    uniqueName
  }

  // BFS algorithm that checks if there exists a path from 'source' to 'target', and returns true if there does
  def bfs(source: Node, target: Node, succ: Map[Node, Set[Edge]]) : Boolean = {
    var visited = Set.empty[Node]
    val queue = mutable.Queue.empty[Node]
    queue.enqueue(source)
    var b = false

    while (queue.nonEmpty) {
      val size = queue.size
      for (i <- 0 until size) {
        val curr = queue.dequeue()
        if (curr eq target) b = true
        visited += curr

        val edges = succ.getOrElse(curr, Set.empty)
        edges.foreach(e =>
          if (!visited.contains(e.to)) queue.enqueue(e.to)
        )
      }
    }

    b
  }
  
  def apply(cfg: Cfgs): Sdg = {
    val declarations = Declarations.analyze(cfg.program)

    // Merge the successor/predecessor maps, taking union of the set of edges
    def merge[A,B](a: Map[A, Set[B]], b: Map[A, Set[B]]): Map[A, Set[B]] =
      b.foldLeft(a) { case (acc, (n, x)) =>
        acc.updated(n, acc.getOrElse(n, Set.empty[B]) ++ x)
      }

    var succ = Map.empty[Node, Set[Edge]]
    var pred = Map.empty[Node, Set[Edge]]
    var edges = Set.empty[Edge]
    def addEdge(edge: Edge): Unit = {
      edges += edge
      succ = succ.updated(edge.from, succ.getOrElse(edge.from, Set.empty[Edge]) + edge)
      pred = pred.updated(edge.to, pred.getOrElse(edge.to, Set.empty[Edge]) + edge)
    }

    val main = cfg.main
    val mainPdg = Pdg.apply(main)
    val funPdgMap = cfg.functions.toList.map((funId, graph) => (funId, Pdg.apply(graph))).toMap
    val funPdgs = funPdgMap.map((_, pdg) => pdg).toList

    // Control flow from main start node to its pdg nodes
    val mainStartNode = StartNode(Ast.getDummy, Ast.getDummy)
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
        val inNode = new InNode(assignment, cfg.funBodies(funId).origin)
        inNodes = inNodes.updated(funId, inNodes(funId) ++ List(inNode))
      })

      startNodeMap = startNodeMap.updated(funId, new StartNode(cfg.funBodies(funId).origin, cfg.funBodies(funId).decl))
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
    var callInNodes = Map.empty[CallNode, Set[Node]]

    for (n <- pdgNodes) {
      n match {
        case call: CallNode =>
          // Add call edge to the called function's start node
          addEdge(CallEdge(call, startNodeMap(call.function)))

          val functionInNodes = inNodes(call.function)

          for ((paramInNode, arg) <- functionInNodes.zip(call.arguments)) {
            // Add actual in nodes
            val assignment = AssignmentExp(paramInNode.getInName, arg)
            val callInNode = InNode(assignment, call.origin)
            val currInNodes = callInNodes.getOrElse(call, Set.empty)
            callInNodes = callInNodes.updated(call, currInNodes + callInNode)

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

    /**
     * Add declaration and dataflow edges from caller to callee, then dataflow
     * edges from callee back to caller. Each traversal uses its own CFG connections.
     */
    def addPdgFlow(callerCfg: Cfg.Graph, callerPdg: Pdg,
                   calleeCfg: Cfg.Graph, calleePdg: Pdg): Unit = {
      val callerNodes = callerPdg.nodes.toSet
      val localSucc = merge(callerCfg.succ, calleeCfg.succ)
        .withDefaultValue(Set.empty[Node])

      def withConnections(connections: Set[(Node, Node)]): Map[Node, Set[Node]] =
        connections.foldLeft(localSucc) { case (acc, (from, to)) =>
          acc.updated(from, acc.getOrElse(from, Set.empty[Node]) + to)
        }

      // Include existing SDG edges too, since the same pair can be visited again.
      val existingEdges = callerPdg.edges ++ calleePdg.edges ++ edges
      val dataPairs = mutable.Set.from(existingEdges.collect {
        case edge: DataflowEdge => (edge.from, edge.to)
      })
      val declarationPairs = mutable.Set.from(existingEdges.collect {
        case edge: DeclarationEdge => (edge.from, edge.to)
      })

      def addDataflow(source: Pdg, flowSucc: Map[Node, Set[Node]]): Unit = {
        for (n <- source.nodes;
             u <- Pdg.dataflowTo(n, Pdg.defines(n), flowSucc, Set.empty)) {
          if (dataPairs.add((n, u))) addEdge(DataflowEdge(n, u))
        }
      }

      for (n <- callerPdg.nodes; u <- Pdg.declarationTo(n, calleePdg.nodes)) {
        if (declarationPairs.add((n, u))) addEdge(DeclarationEdge(n, u))
      }

      val callConnections = cfg.callEdges.filter { (from, to) =>
        callerNodes.contains(from) && (to eq calleeCfg.entry)
      }
      addDataflow(callerPdg, withConnections(callConnections))

      val returnConnections = cfg.afterCallEdges.filter { (from, to) =>
        (from eq calleeCfg.exit) && callerNodes.contains(to)
      }
      addDataflow(calleePdg, withConnections(returnConnections))
    }

    var dataflowMap = Map.empty[Ir.FunctionId, Set[Edge]]
    // Add dataflow and declaration edges across function PDGs
    for (funId <- funPdgMap.keys) {
      val funPdg = funPdgMap(funId)
      addPdgFlow(main, mainPdg, cfg.functions(funId), funPdg)

      // Data flow successors
      val returnEdges = cfg.afterCallEdges.filter((from, to) => from eq cfg.functions(funId).exit)
      var tempSucc = merge(main.succ, cfg.functions(funId).succ)
      returnEdges.foreach((from, to) =>
        val currentSuccessors = tempSucc(from)
        tempSucc = tempSucc.updated(from, currentSuccessors + to))
      
      for (n <- funPdg.nodes) {
        val dataflowTo = Pdg.dataflowTo(n, Pdg.defines(n), tempSucc, Set.empty)
        dataflowTo.foreach(u =>
          val sameEdges = (mainPdg.edges ++ funPdg.edges).filter {
            case d: DataflowEdge => (d.from eq n) && (d.to eq u)
            case _ => false
          }
          if (sameEdges.isEmpty) addEdge(DataflowEdge(n, u))
        )
      }

      // Data flow from formal in-nodes to function body
      for (n <- inNodes(funId)) {
        val funCfg = cfg.functions(funId)
        val tempSucc = funCfg.succ.updated(n, Set(funCfg.entry))

        val dataflowTo = Pdg.dataflowTo(n, Pdg.defines(n), tempSucc, Set.empty)
        dataflowTo.foreach(u =>
          val edge = DataflowEdge(n, u)
          addEdge(edge)
          val currEdges = dataflowMap.getOrElse(funId, Set.empty)
          dataflowMap = dataflowMap.updated(funId, currEdges + edge)
        )
      }

      val calledFunctionIds = funPdg.nodes.collect { case call: CallNode => call.function }.toSet
      for (calledFunctionId <- calledFunctionIds) {
        addPdgFlow(cfg.functions(funId), funPdg,
          cfg.functions(calledFunctionId), funPdgMap(calledFunctionId))
      }
    }

    // Connect each actual input to the definition of its argument temporary.
    val pdgEdges: Set[Edge] =
      (mainPdg.edges ++ funPdgs.flatMap(_.edges)).toSet

    for {
      (call, actualInputs) <- callInNodes
      actual <- actualInputs
      edge <- pdgEdges.collect {
        case e: DataflowEdge if e.to eq call => e
      }
      if (Pdg.defines(edge.from) & Pdg.references(actual)).nonEmpty
    } {
      addEdge(DataflowEdge(edge.from, actual))
    }

    //Summary edges
    // Use local PDG edges and data edges.
    // Exclude the synthetic call-to-after-call control edges.
    val dataEdges: Set[Edge] = edges.collect {
      case e: DataflowEdge => e: Edge
    }
    val baseEdges = pdgEdges ++ dataEdges

    val calls = pdgNodes.collect { case c: CallNode => c }

    // Associate each actual input with its formal input and call.
    val inputTransfers = calls.flatMap { call =>
      val actualInputs = callInNodes.getOrElse(call, Set.empty[Node])

      edges.collect {
        case CallEdge(actual, formal)
          if actualInputs.contains(actual) &&
            inNodes(call.function).contains(formal) =>
          (call, actual, formal)
      }
    }

    // Reuse the cross-function data edges created by addPdgFlow.
    val capturedReads = for {
      caller <- main :: cfg.functions.values.toList
      call <- caller.nodes.collect { case c: CallNode => c }
      calleeNodes = cfg.functions(call.function).nodes.toSet
      edge <- dataEdges
      if caller.nodes.contains(edge.from) &&
        !calleeNodes.contains(edge.from) &&
        calleeNodes.contains(edge.to)
    } yield (call, edge)

    // Local connections used only for summary computation.
    var capturedResults = Set.empty[(Node, Node)]
    var changed = true

    while (changed) {
      changed = false

      val summaries: Set[Edge] = edges.collect {
        case e: SummaryEdge => e: Edge
      }

      val captureEdges: Set[Edge] = capturedResults.map {
        case (definition, after) =>
          DataflowEdge(definition, after): Edge
      }

      val searchSucc =
        (baseEdges ++ summaries ++ captureEdges).groupBy(_.from)

      // A captured definition influences this call's result if its
      // corresponding read can affect the function's return.
      for ((call, edge) <- capturedReads) {
        if (bfs(edge.to, cfg.functions(call.function).exit, searchSucc)) {
          val pair = (edge.from, call.after: Node)

          if (!capturedResults.contains(pair)) {
            capturedResults += pair
            changed = true
          }
        }
      }

      // Compute ordinary actual-input-to-after-call summary edges.
      for ((call, actual, formal) <- inputTransfers) {
        if (bfs(formal, cfg.functions(call.function).exit, searchSucc)) {
          val summary = SummaryEdge(actual, call.after)

          if (!edges.contains(summary)) {
            addEdge(summary)
            changed = true
          }
        }
      }
    }

    // Construct the final SDG
    val allNodes =
      pdgNodes ++
        startNodeMap.toList.map((_, n) => n) ++
        inNodes.toList.map((_, l) => l).flatten() ++
        callInNodes.toList.map((_, n) => n).flatten() ++
        List(mainStartNode)
    val pdgs = mainPdg :: funPdgs
    val successors = pdgs.foldLeft(succ)((acc, pdg) => merge(acc, pdg.succ))
    val predecessors = pdgs.foldLeft(pred)((acc, pdg) => merge(acc, pdg.pred))

    new Sdg(allNodes, mainPdg, funPdgMap, successors, predecessors, cfg.program)
  }

  def backwardsSlice(sdg: Sdg, criterion: Node): Set[Node] = {
    def phase1(sdg: Sdg, criterion: Node) : Set[Node] = {
      var visited = Set.empty[Node]
      val pending = scala.collection.mutable.Queue.empty[Node]

      pending.enqueue(criterion)

      while (pending.nonEmpty) {
        val currNode = pending.dequeue()

        if (!visited.contains(currNode)) {
          visited = visited + currNode

          for (edge <- sdg.pred.getOrElse(currNode, Set.empty[Edge])) {
            edge match {
              case ReturnEdge(_, _) =>
              case _ => pending.enqueue(edge.from)
            }
          }
        }
      }

      visited
    }

    def phase2(sdg: Sdg, s1: Set[Node]) : Set[Node] = {
      var visited = Set.empty[Node]
      val pending = scala.collection.mutable.Queue.empty[Node]

      for (start <- s1) {
        if (!visited.contains(start)) pending.enqueue(start)

        while (pending.nonEmpty) {
          val currNode = pending.dequeue()

          if (!visited.contains(currNode)) {
            visited = visited + currNode

            for (edge <- sdg.pred.getOrElse(currNode, Set.empty[Edge])) {
              edge match {
                case CallEdge(_, _) =>
                case _ => pending.enqueue(edge.from)
              }
            }
          }
        }
      }

      visited
    }

    val s1 = phase1(sdg, criterion)
    phase2(sdg, s1)
  }
}