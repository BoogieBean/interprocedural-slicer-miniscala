package miniscala

import miniscala.Ast.{AstNode, Decl, DeclOrExp, Exp}
import miniscala.Ast2Cfg.CallNode

object Ast2Cfg {
  sealed abstract class Node {
    def astNode: AstNode

    def index: Int
  }

  class StatementNode(val astNode: AstNode, val index: Int) extends Node {
    override def toString: String = s"statement $index"
  }

  // The local edge to `after` summarizes execution of the callee.
  // The function identity refers to its separate graph in Cfgs.functions.
  class CallNode(val function: FunctionId,
                 val arguments: List[Exp],
                 val result: Ast.VarExp,
                 val index: Int) extends Node {
    val astNode: Ast.CallExp = {
      val callee = Ast.VarExp(function.name).setPos(result.pos)
      Ast.CallExp(callee, arguments).setPos(result.pos)
    }

    val after: AfterCallNode = new AfterCallNode(this)
    
    override def toString: String = s"call $index"

  }

  class AfterCallNode(val call: CallNode) extends Node {

    // The call expression supplies source metadata; this node binds its result.
    def astNode: Ast.CallExp = call.astNode

    def result: Ast.VarExp = call.result

    def index: Int = call.index + 1

    override def toString: String = s"after call $index"
  }

  class ReturnNode(val value: Exp, val origin: AstNode, val index: Int) extends Node {
    def astNode: Exp = value

    override def toString: String = s"return $index"
  }

  sealed trait Step

  case class Simple(node: DeclOrExp) extends Step

  case class Branch(condition: Exp,
                    thenSteps: List[Step],
                    elseSteps: Option[List[Step]],
                    doBranch: Boolean) extends Step

  case class Call(
                   function: FunctionId,
                   arguments: List[Exp],
                   result: Exp
                 ) extends Step

  case class Return(
                     value: Exp,
                     origin: AstNode
                   ) extends Step

  case class NormalizedProgram(
                                mainSteps: List[Step],
                                functions: List[FunctionBody]
                              )

  class FunctionId(val name: Ast.Id)

  class FunctionBody(
                      val id: FunctionId,
                      val parameters: List[Ast.Id],
                      val steps: List[Step],
                      val origin: Ast.DefDecl
                    )











  /**
   * The control-flow graph of one function. The nodes are listed in the order of the statements.
   * The successors of a node are given by succ, and its predecessors by pred.
   */
  case class Graph(
                    program: Exp,
                    nodes: List[Node],
                    succ: Map[Node, Set[Node]],
                    pred: Map[Node, Set[Node]],
                    entry: Node,
                    exit: Node,
                    branchTargets: Map[Node, (Node, Node)] // true target, false target
                  )
  case class Cfgs(
                 main: Graph,
                 functions: Map[FunctionId, Graph],
                 callEdges: Set[(Node, Node)],
                 afterCallEdges: Set[(Node, Node)],
                 )



  /**
   * Flattens the program into statements in evaluation order.
   * A block's final expression is substituted into the enclosing expression.
   * The result is a CFG statement sequence, not a parser-valid block: vals and
   * vars may be interleaved. Names are made unique when scopes would collide.
   */
  def normalize(program: Exp): NormalizedProgram = {
    type Env = Map[Ast.Id, Ast.Id]
    type FunEnv = Map[Ast.Id, FunctionId]
    val functionBodies =
      scala.collection.mutable.ListBuffer.empty[FunctionBody]

    /*
    ValDecl("x", None, VarExp("y"))
    ├─ "x"          → Set("x")
    ├─ None         → Set()
    └─ VarExp("y")
         └─ "y"     → Set("y")
    */

    // Reserve source names so generated names cannot capture another identifier.
    def identifiers(value: Any): Set[String] = value match {
      case s: String => Set(s)
      case p: Product => p.productIterator.flatMap(identifiers).toSet // product returns a collection of the values of a case object
      case _ => Set.empty[String]
    }

    val reserved = identifiers(program)
    var used = Vars.freeVars(program)

    var nextName = 0

    def fresh(base: String): String = { // for creating temp variables
      var name = ""
      while (name.isEmpty || reserved.contains(name) || used.contains(name)) {
        nextName += 1
        name = s"${base}_$nextName"
      }
      used += name
      name
    }

    def declare(name: String): String = { // for making unique variable names if a
      if (used.contains(name)) fresh(name)
      else {
        used += name; name
      }
    }

    // Used when making new ast nodes for temporary operations
    def at[T <: AstNode](node: T, original: AstNode): T =
      node.setPos(original.pos)

    def writes(step: Step): Set[Ast.Id] = step match {
      case Simple(node) =>
        writesAst(node)

      case Branch(condition, thenSteps, elseSteps, _) =>
        val conditionWrites = writesAst(condition)
        val thenWrites = thenSteps.flatMap(s => writes(s)).toSet


        val elseWrites = elseSteps match {
          case None => Set.empty[Ast.Id]
          case Some(v) => v.flatMap(s => writes(s)).toSet
        }

        conditionWrites ++ thenWrites ++ elseWrites

      case Return(value, _) =>
        writesAst(value)

      case Call(_, args, result) =>
        val argsWrites = args.foldLeft(Set.empty[Ast.Id])((acc, arg) => acc ++ writesAst(arg))
        val resultWrites = writesAst(result)

        argsWrites ++ resultWrites
    }

    // Variables assigned while evaluating this AST expression.
    // Declaring a fresh local variable does not overwrite an existing binding,
    // but evaluating its initializer can have side effects.
    def writesAst(node: DeclOrExp): Set[Ast.Id] = node match {
      case Ast.AssignmentExp(x, rhs) => writesAst(rhs) + x
      case Ast.ValDecl(_, _, rhs) => writesAst(rhs)
      case Ast.VarDecl(_, _, rhs) => writesAst(rhs)
      case Ast.BinOpExp(left, _, right) => writesAst(left) ++ writesAst(right)
      case Ast.UnOpExp(_, arg) => writesAst(arg)
      case _ => Set.empty[Ast.Id]
    }

    // Return statements to execute first, followed by the remaining value expression.
    def expression(exp: Exp, env: Env, funEnv: FunEnv): (List[Step], Option[Exp]) = exp match {
      case literal: Ast.Literal => (Nil, Some(literal))
      case Ast.VarExp(x) =>
        val value = at(Ast.VarExp(env.getOrElse(x, x)), exp)
        (Nil, Some(value))
      case Ast.TupleExp(Nil) => (Nil, Some(exp)) // Unit, also the result of an empty block.
      case Ast.UnOpExp(op, arg) =>
        val (before, argVal) = expression(arg, env, funEnv)
        val value = at(Ast.UnOpExp(op, argVal.get), exp)
        (before, Some(value))
      case Ast.AssignmentExp(x, rhs) =>
        val (before, rhsVal) = expression(rhs, env, funEnv)
        val value = at(Ast.AssignmentExp(env.getOrElse(x, x), rhsVal.get), exp)
        (before, Some(value))
      case Ast.BinOpExp(left, op, right) =>
        val (leftBefore, leftValue) = expression(left, env, funEnv)
        val (rightBefore, rightValue) = expression(right, env, funEnv)

        val shortCircuit = op.isInstanceOf[Ast.AndAndBinOp] || op.isInstanceOf[Ast.OrOrBinOp]
        if (shortCircuit && rightBefore.nonEmpty)
          throw MiniScalaError(s"Unsupported feature: $exp", exp.pos) // Hoisting the right operand would execute it unconditionally.

        val canDelayLeft = leftValue match {
          case Some(_: Ast.Literal) => true
          // case _: Some[Ast.Literal] => true
          case Some(Ast.VarExp(x)) => !rightBefore.exists(s => writes(s).contains(x))
          case _ => false
        }
        if (rightBefore.nonEmpty && !canDelayLeft) {
          // Save the left value before executing statements from the right operand.
          val name = fresh("temp")
          val saved = Simple(at(Ast.ValDecl(name, None, leftValue.get), left))
          val read = at(Ast.VarExp(name), left)
          val value = at(Ast.BinOpExp(read, op, rightValue.get), exp)
          (leftBefore ++ List(saved) ++ rightBefore, Some(value))
        } else {
          val value = at(Ast.BinOpExp(leftValue.get, op, rightValue.get), exp)
          (leftBefore ++ rightBefore, Some(value))
        }
      case Ast.BlockExp(vals, vars, defs, classes, exps) =>
        if (classes.nonEmpty)
          throw MiniScalaError(s"Unsupported feature: $exp", exp.pos)

        var localEnv = env
        var localFunEnv = funEnv
        val before = List.newBuilder[Step]
        for (decl <- vals ++ vars) {
          val (statements, updatedEnv) = declaration(decl, localEnv, localFunEnv)
          before ++= statements
          localEnv = updatedEnv
          localFunEnv = localFunEnv -- Vars.declaredVars(decl)
        }

        // Register every sibling function before processing any body.
        val registeredFuns = defs.map { d =>
          d -> new FunctionId(d.fun)
        }

        localFunEnv =
          funEnv ++ registeredFuns.map { case (d, id) =>
            d.fun -> id
          }

        // Normalize bodies separately from the enclosing block's steps.
        for ((d, id) <- registeredFuns) {
          var bodyEnv = localEnv

          // Map parameters to their new names
          val parameterNames = d.params.map { parameter =>
            val name = declare(parameter.x)
            bodyEnv = bodyEnv.updated(parameter.x, name)
            name
          }

          val (bodySteps, bodyValue) =
            expression(d.body, bodyEnv, localFunEnv)

          val result = bodyValue.getOrElse {
            throw new MiniScalaError(
              "Function body must produce a normalized result",
              d.body.pos
            )
          }

          functionBodies += FunctionBody(
            id,
            parameterNames,
            bodySteps :+ Return(result, d.body),
            d
          )
        }



        for (e <- exps.dropRight(1)) {
          val (statements, value) = expression(e, localEnv, localFunEnv)
          before ++= statements
          if (value.nonEmpty) {
            before += Simple(value.get)
          }
        }
        exps.lastOption match {
          case Some(last) =>
            val (statements, value) = expression(last, localEnv, localFunEnv)
            (before.result() ++ statements, value)
          case None =>
            val value = at(Ast.TupleExp(Nil), exp)
            (before.result(), Some(value))
        }
      case Ast.IfThenElseExp(condexp, thenexp, elseexp) =>
        val (condbefore, condval) = expression(condexp, env, funEnv)
        val (thenbefore, thenval) = expression(thenexp, env, funEnv)
        val (elsebefore, elseval) = expression(elseexp, env, funEnv)

        val branch = Branch(
          condval.get,
          thenbefore ++ List(Simple(thenval.get)),
          Some(elsebefore ++ List(Simple(elseval.get))),
          doBranch=false
        )

        (condbefore ++ List(branch), None)
      case Ast.WhileExp(cond, body) =>
        val (condbefore, condval) = expression(cond, env, funEnv)
        val (bodybefore, bodyval) = expression(body, env, funEnv)

        val branch = Branch(
          condval.get,
          bodybefore ++ List(Simple(bodyval.get)),
          None,
          doBranch=false
        )

        (condbefore ++ List(branch), None)

      case Ast.DoWhileExp(body, cond) =>
        val (bodybefore, bodyval) = expression(body, env, funEnv)
        val (condbefore, condval) = expression(cond, env, funEnv)

        val branch = Branch(
          condval.get,
          bodybefore ++ List(Simple(bodyval.get)),
          None,
          doBranch=true
        )

        (branch :: condbefore, None)



      case Ast.CallExp(Ast.VarExp(name), args) =>
        val function = funEnv.getOrElse(
          name,
          throw MiniScalaError(
            s"Unsupported call: '$name' is not a directly declared function in scope",
            exp.pos
          )
        )

        val before = List.newBuilder[Step]
        val arguments = args.map { arg =>
          val (argBefore, argValue) = expression(arg, env, funEnv)
          before ++= argBefore
          val value = argValue.getOrElse {
            throw MiniScalaError("Argument must produce a normalized value", arg.pos)
          }

          // Evaluate this argument before any effects from later arguments.
          val name = fresh("argument")
          before += Simple(at(Ast.ValDecl(name, None, value), arg))
          at(Ast.VarExp(name), arg)
        }

        val result = at(Ast.VarExp(fresh("callResult")), exp)
        before += Call(function, arguments, result)
        (before.result(), Some(result))



      case _ => throw MiniScalaError(s"Unsupported feature: $exp", exp.pos)
    }

    def declaration(decl: Ast.Decl, env: Env, funEnv: FunEnv): (List[Step], Env) = {
      val (name, opttype, rhs) = decl match {
        case Ast.ValDecl(x, t, e) => (x, t, e)
        case Ast.VarDecl(x, t, e) => (x, t, e)
        case _ => throw MiniScalaError(s"Unsupported feature: $decl", decl.pos)
      }
      // Resolve the initializer before introducing the declaration into scope.
      val (before, value) = expression(rhs, env, funEnv)
      val uniqueName = declare(name)
      val binding = decl match {
        case _: Ast.ValDecl => at(Ast.ValDecl(uniqueName, opttype, value.get), decl)
        case _ => at(Ast.VarDecl(uniqueName, opttype, value.get), decl)
      }
      (before ++ List(Simple(binding)), env + (name -> uniqueName))
    }

    val (before, value) =
      expression(program, Map.empty, Map.empty)

    val result = value.getOrElse {
      throw new MiniScalaError(
        "Program must produce a normalized result",
        program.pos
      )
    }

    NormalizedProgram(
      before :+ Simple(result),
      functionBodies.toList
    )
  }



  def makeGraph(program: Exp, steps: List[Step]): Graph = {
    def group(
               edges: List[(Node, Node)]
             ): Map[Node, Set[Node]] =
      edges
        .groupMap(_._1)(_._2)
        .view
        .mapValues(_.toSet)
        .toMap
        .withDefaultValue(Set.empty[Node])

    var nodes = List.empty[Node]
    var edges = List.empty[(Node, Node)]
    var branchTargets = Map.empty[Node, (Node, Node)]

    def newNode(ast: AstNode): Node = {
      val n = new StatementNode(ast, nodes.size)
      nodes = n :: nodes
      n
    }

    def addEdge(from: Node, to: Node): Unit = {
      edges = (from, to) :: edges
    }

    // Build these steps so execution continues at `next`.
    // Return the first node to execute.
    def build(steps: List[Step], next: Node): Node =
      steps match {
        case Nil =>
          next

        case step :: rest =>
          // First build everything that follows this step.
          val continuation = build(rest, next)

          step match {
            case Simple(ast) =>
              val current = newNode(ast)
              addEdge(current, continuation)
              current

            case Call(function, arguments, result: Ast.VarExp) =>
              val current = new CallNode(function, arguments, result, nodes.size)
              nodes = current :: current.after :: nodes
              //addEdge(current, current.after)
              addEdge(current.after, continuation)
              current

            case Call(_, _, result) =>
              throw MiniScalaError("Call result must be a variable", result.pos)

            case Return(_, origin) =>
              // Normalization emits one trailing Return, handled as the exit.
              throw MiniScalaError("Return must be the final step of a function", origin.pos)

            case Branch(condition, thenSteps, elseSteps, doBranch) =>
              val cond = newNode(condition)

              // Loop bodies return to the condition; if branches continue after the if.
              val thenNext = if (elseSteps.isEmpty) cond else continuation
              val thenEntry = build(thenSteps, thenNext)

              addEdge(cond, thenEntry)

              val elseEntry = elseSteps match {
                case Some(v) =>
                  val elseBranch = build(v, continuation)
                  addEdge(cond, elseBranch)
                  elseBranch
                case None =>
                  addEdge(cond, continuation)
                  continuation
              }

              // succ is a Set, so keep the branch labels separately.
              branchTargets =
                branchTargets.updated(cond, (thenEntry, elseEntry))

              if (doBranch) thenEntry else cond
          }
      }

    // val NormalizedProgram(steps, functionSteps) = normalize(program)

    // Use the final result expression as the actual exit.
    // This also gives backward slicing a meaningful criterion.
    val exit = steps.lastOption match {
      case Some(Simple(result)) =>
        newNode(result)

      case Some(Return(value, origin)) =>
        val current = new ReturnNode(value, origin, nodes.size)
        nodes = current :: nodes
        current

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
    val normalized = normalize(program)

    val mainGraph = makeGraph(program, normalized.mainSteps)

    val functionsGraphs = normalized.functions.map {
      body =>
        body.id -> makeGraph(body.origin.body, body.steps)
    }.toMap

    var callEdges = Set.empty[(Node, Node)]
    var afterCallEdges = Set.empty[(Node, Node)]

    for (graph <- mainGraph :: functionsGraphs.toList.map((_, y) => y)) {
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


    Cfgs(mainGraph, functionsGraphs, callEdges, afterCallEdges)


  }
}



  /*
  /**
   * Builds the control-flow graphs of a program.
   */
  def apply(program: Exp): Graph = {
    def group(edges: List[(Node, Node)]): Map[Node, Set[Node]] =
      edges.groupBy((from, _) => from).map((from, es) => (from, es.map((_, to) => to).toSet)).withDefaultValue(Set())
    
    val statementsWithIndex = statementList(program).zipWithIndex
    val nodes = statementsWithIndex.map(StatementNode(s => (s._1, s._2)))

    var edges = List.empty[(Node, Node)]

    for (i <- nodes.indices.dropRight(1)) {
      val successor = nodes(i+1)
      edges = (nodes(i) -> successor) :: edges
    }

    val succ = group(edges)
    val pred = group(edges.map((from, to) => (to, from)))

    Graph(program, nodes, succ, pred)
  }
}
*/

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
