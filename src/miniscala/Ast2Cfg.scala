package miniscala

import miniscala.Ast.{AstNode, Decl, DeclOrExp, Exp}

object Ast2Cfg {
  sealed abstract class Node {
    def astNode: AstNode

    def index: Int
  }

  class statementNode(val astNode: AstNode, val index: Int) extends Node {
    override def toString: String = s"statement $index"
  }

  /**
   * The control-flow graph of one function. The nodes are listed in the order of the statements.
   * The successors of a node are given by succ, and its predecessors by pred.
   */
  case class Graph(program: Exp, nodes: List[Node],
                   succ: Map[Node, Set[Node]], pred: Map[Node, Set[Node]]) {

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
   * Flattens the program into statements in evaluation order.
   * A block's final expression is substituted into the enclosing expression.
   * The result is a CFG statement sequence, not a parser-valid block: vals and
   * vars may be interleaved. Names are made unique when scopes would collide.
   */
  def statementList(program: DeclOrExp): List[DeclOrExp] = {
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
      else { used += name; name }
    }

    // Used when making new ast nodes for temporary operations 
    def at[T <: AstNode](node: T, original: AstNode): T =
      node.setPos(original.pos)

    // find out what variables are updated/written to 
    def writes(node: DeclOrExp): Set[Ast.Id] = node match { 
      case Ast.AssignmentExp(x, rhs) => writes(rhs) + x
      case Ast.ValDecl(_, _, rhs) => writes(rhs)
      case Ast.VarDecl(_, _, rhs) => writes(rhs)
      case Ast.BinOpExp(left, _, right) => writes(left) ++ writes(right)
      case Ast.UnOpExp(_, arg) => writes(arg)
      case _ => Set.empty[Ast.Id]
    }

    // Return statements to execute first, followed by the remaining value expression.
    def expression(exp: Exp, env: Env): (List[DeclOrExp], Exp) = exp match {
      case literal: Ast.Literal => (Nil, literal)
      case Ast.VarExp(x) => (Nil, at(Ast.VarExp(env.getOrElse(x, x)), exp))
      case Ast.TupleExp(Nil) => (Nil, exp) // Unit, also the result of an empty block.
      case Ast.UnOpExp(op, arg) =>
        val (before, value) = expression(arg, env)
        (before, at(Ast.UnOpExp(op, value), exp))
      case Ast.AssignmentExp(x, rhs) =>
        val (before, value) = expression(rhs, env)
        (before, at(Ast.AssignmentExp(env.getOrElse(x, x), value), exp))
      case Ast.BinOpExp(left, op, right) =>
        val (leftBefore, leftValue) = expression(left, env)
        val (rightBefore, rightValue) = expression(right, env)
        
        val shortCircuit = op.isInstanceOf[Ast.AndAndBinOp] || op.isInstanceOf[Ast.OrOrBinOp]
        if (shortCircuit && rightBefore.nonEmpty)
          throw MiniScalaError(s"Unsupported feature: $exp", exp.pos) // Hoisting the right operand would execute it unconditionally.

        val canDelayLeft = leftValue match {
          case _: Ast.Literal => true
          case Ast.VarExp(x) => !rightBefore.exists(s => writes(s).contains(x))
          case _ => false
        }
        if (rightBefore.nonEmpty && !canDelayLeft) {
          // Save the left value before executing statements from the right operand.
          val name = fresh("temp")
          val saved = at(Ast.ValDecl(name, None, leftValue), left)
          val read = at(Ast.VarExp(name), left)
          (leftBefore ++ List(saved) ++ rightBefore, at(Ast.BinOpExp(read, op, rightValue), exp))
        } else {
          (leftBefore ++ rightBefore, at(Ast.BinOpExp(leftValue, op, rightValue), exp))
        }
      case Ast.BlockExp(vals, vars, defs, classes, exps) =>
        if (defs.nonEmpty || classes.nonEmpty)
          throw MiniScalaError(s"Unsupported feature: $exp", exp.pos)
        var localEnv = env
        val before = List.newBuilder[DeclOrExp]
        for (decl <- vals ++ vars) {
          val (statements, updatedEnv) = declaration(decl, localEnv)
          before ++= statements
          localEnv = updatedEnv
        }
        for (e <- exps.dropRight(1)) {
          val (statements, value) = expression(e, localEnv)
          before ++= statements
          before += value
        }
        exps.lastOption match {
          case Some(last) =>
            val (statements, value) = expression(last, localEnv)
            (before.result() ++ statements, value)
          case None => (before.result(), at(Ast.TupleExp(Nil), exp))
        }
      case _ => throw MiniScalaError(s"Unsupported feature: $exp", exp.pos)
    }

    def declaration(decl: Ast.Decl, env: Env): (List[DeclOrExp], Env) = {
      val (name, opttype, rhs) = decl match {
        case Ast.ValDecl(x, t, e) => (x, t, e)
        case Ast.VarDecl(x, t, e) => (x, t, e)
        case _ => throw MiniScalaError(s"Unsupported feature: $decl", decl.pos)
      }
      // Resolve the initializer before introducing the declaration into scope.
      val (before, value) = expression(rhs, env)
      val uniqueName = declare(name)
      val binding = decl match {
        case _: Ast.ValDecl => at(Ast.ValDecl(uniqueName, opttype, value), decl)
        case _ => at(Ast.VarDecl(uniqueName, opttype, value), decl)
      }
      (before ++ List(binding), env + (name -> uniqueName))
    }

    program match {
      case decl: Ast.Decl => declaration(decl, Map.empty)._1
      case exp: Exp =>
        val (before, value) = expression(exp, Map.empty)
        before ++ List(value)
    }
  }

  /**
   * Builds the control-flow graphs of a program.
   */
  def apply(program: Exp): Graph = {
    def group(edges: List[(Node, Node)]): Map[Node, Set[Node]] =
      edges.groupBy((from, _) => from).map((from, es) => (from, es.map((_, to) => to).toSet)).withDefaultValue(Set())
    
    val statementsWithIndex = statementList(program).zipWithIndex
    val nodes = statementsWithIndex.map(s => statementNode(s._1, s._2))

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
