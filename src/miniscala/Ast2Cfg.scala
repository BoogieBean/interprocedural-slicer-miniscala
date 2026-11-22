package miniscala

import miniscala.Ast.{AstNode, Decl, DeclOrExp, Exp}

object Ast2Cfg {
  sealed abstract class Node {
    def astNode: AstNode

    def index: Int
  }

  class StatementNode(val astNode: AstNode, val index: Int) extends Node {
    override def toString: String = s"statement $index"
  }

  sealed trait Step

  case class Simple(node: DeclOrExp) extends Step

  case class Branch(condition: Exp,
                    thenSteps: List[Step],
                    elseSteps: Option[List[Step]],
                    doBranch: Boolean) extends Step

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

  /**
   * Flattens the program into statements in evaluation order.
   * A block's final expression is substituted into the enclosing expression.
   * The result is a CFG statement sequence, not a parser-valid block: vals and
   * vars may be interleaved. Names are made unique when scopes would collide.
   */
  def statementList(program: DeclOrExp): List[Step] = {
    type Env = Map[Ast.Id, Ast.Id]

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
    var used = program match {
      case e: Exp => Vars.freeVars(e)
      case d: Ast.Decl => Vars.freeVars(d)
    }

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
    def expression(exp: Exp, env: Env): (List[Step], Option[Exp]) = exp match {
      case literal: Ast.Literal => (Nil, Some(literal))
      case Ast.VarExp(x) =>
        val value = at(Ast.VarExp(env.getOrElse(x, x)), exp)
        (Nil, Some(value))
      case Ast.TupleExp(Nil) => (Nil, Some(exp)) // Unit, also the result of an empty block.
      case Ast.UnOpExp(op, arg) =>
        val (before, argVal) = expression(arg, env)
        val value = at(Ast.UnOpExp(op, argVal.get), exp)
        (before, Some(value))
      case Ast.AssignmentExp(x, rhs) =>
        val (before, rhsVal) = expression(rhs, env)
        val value = at(Ast.AssignmentExp(env.getOrElse(x, x), rhsVal.get), exp)
        (before, Some(value))
      case Ast.BinOpExp(left, op, right) =>
        val (leftBefore, leftValue) = expression(left, env)
        val (rightBefore, rightValue) = expression(right, env)

        val shortCircuit = op.isInstanceOf[Ast.AndAndBinOp] || op.isInstanceOf[Ast.OrOrBinOp]
        if (shortCircuit && rightBefore.nonEmpty)
          throw MiniScalaError(s"Unsupported feature: $exp", exp.pos) // Hoisting the right operand would execute it unconditionally.

        val canDelayLeft = leftValue match {
          case _: Some[Ast.Literal] => true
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
        if (defs.nonEmpty || classes.nonEmpty)
          throw MiniScalaError(s"Unsupported feature: $exp", exp.pos)
        var localEnv = env
        val before = List.newBuilder[Step]
        for (decl <- vals ++ vars) {
          val (statements, updatedEnv) = declaration(decl, localEnv)
          before ++= statements
          localEnv = updatedEnv
        }
        for (e <- exps.dropRight(1)) {
          val (statements, value) = expression(e, localEnv)
          before ++= statements
          if (value.nonEmpty) {
            before += Simple(value.get)
          }
        }
        exps.lastOption match {
          case Some(last) =>
            val (statements, value) = expression(last, localEnv)
            (before.result() ++ statements, value)
          case None =>
            val value = at(Ast.TupleExp(Nil), exp)
            (before.result(), Some(value))
        }
      case Ast.IfThenElseExp(condexp, thenexp, elseexp) =>
        val (condbefore, condval) = expression(condexp, env)
        val (thenbefore, thenval) = expression(thenexp, env)
        val (elsebefore, elseval) = expression(elseexp, env)

        val branch = Branch(
          condval.get,
          thenbefore ++ List(Simple(thenval.get)),
          Some(elsebefore ++ List(Simple(elseval.get))),
          doBranch=false
        )

        (condbefore ++ List(branch), None)
      case Ast.WhileExp(cond, body) =>
        val (condbefore, condval) = expression(cond, env)
        val (bodybefore, bodyval) = expression(body, env)

        val branch = Branch(
          condval.get,
          bodybefore ++ List(Simple(bodyval.get)),
          None,
          doBranch=false
        )

        (condbefore ++ List(branch), None)

      case Ast.DoWhileExp(body, cond) =>
        val (bodybefore, bodyval) = expression(body, env)
        val (condbefore, condval) = expression(cond, env)

        val branch = Branch(
          condval.get,
          bodybefore ++ List(Simple(bodyval.get)),
          None,
          doBranch=true
        )

        (branch :: condbefore, None)
      case _ => throw MiniScalaError(s"Unsupported feature: $exp", exp.pos)
    }

    def declaration(decl: Ast.Decl, env: Env): (List[Step], Env) = {
      val (name, opttype, rhs) = decl match {
        case Ast.ValDecl(x, t, e) => (x, t, e)
        case Ast.VarDecl(x, t, e) => (x, t, e)
        case _ => throw MiniScalaError(s"Unsupported feature: $decl", decl.pos)
      }
      // Resolve the initializer before introducing the declaration into scope.
      val (before, value) = expression(rhs, env)
      val uniqueName = declare(name)
      val binding = decl match {
        case _: Ast.ValDecl => at(Ast.ValDecl(uniqueName, opttype, value.get), decl)
        case _ => at(Ast.VarDecl(uniqueName, opttype, value.get), decl)
      }
      (before ++ List(Simple(binding)), env + (name -> uniqueName))
    }

    program match {
      case decl: Ast.Decl => declaration(decl, Map.empty)._1
      case exp: Exp =>
        val (before, value) = expression(exp, Map.empty)
        if (value.nonEmpty)
          before ++ List(Simple(value.get))
        else
          before
    }
  }

  def apply(program: Exp): Graph = {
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

    val steps = statementList(program)

    // Use the final result expression as the actual exit.
    // This also gives backward slicing a meaningful criterion.
    val exit = steps.lastOption match {
      case Some(Simple(result)) =>
        newNode(result)

      case _ =>
        throw new IllegalArgumentException(
          "statementList must end with Simple(programResult)"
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
