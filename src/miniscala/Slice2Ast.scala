package miniscala

import miniscala.Cfg.Node
import miniscala.Ast.{AstNode, DeclOrExp, Exp, TupleExp}
import miniscala.Sdg.Sdg

import java.util
import scala.collection.mutable

/**
 * Reconstruct an executable program (in the AST representation) from an original program AST and a slice.
 */
object Slice2Ast {
  // Used to mark relevant AST nodes (to keep in the executable slice) and relevant values
  case class Relevance(nodes: util.Set[AstNode], valueNeeded: util.Set[AstNode])

  /**
   * Map from an AstNode to its "parent"/enclosing expression. 
   * @param program The full program AST
   * @return Map from AstNode to its parent in the AST
   */
  private def parentMap(program: Exp): util.IdentityHashMap[AstNode, AstNode] = {
    val parents = new util.IdentityHashMap[AstNode, AstNode]()
    
    def build(node: AstNode): Unit = {
      // Get a list of the children of a node
      val children: List[AstNode] = node match {
        case _: Ast.Literal | _: Ast.VarExp => Nil
        case TupleExp(Nil) => Nil
        case Ast.UnOpExp(_, arg) => List(arg)
        case Ast.BinOpExp(left, _, right) => List(left, right)
        case Ast.AssignmentExp(_, rhs) => List(rhs)
        case Ast.ValDecl(_, _, rhs) => List(rhs)
        case Ast.VarDecl(_, _, rhs) => List(rhs)
        case Ast.BlockExp(vals, vars, defs, classes, exps) =>
          vals ++ vars ++ defs ++ classes ++ exps
        case Ast.DefDecl(_, params, _, body) =>
          params :+ body
        case Ast.CallExp(funexp, args) =>
          funexp :: args
        case _: Ast.FunParam => Nil
        case Ast.IfThenElseExp(condexp, thenexp, elseexp) =>
          condexp :: thenexp :: List(elseexp)
        case Ast.WhileExp(cond, body) =>
          cond :: List(body)
        case Ast.DoWhileExp(body, cond) =>
          body :: List(cond)
        case _ =>
          throw MiniScalaError("Unsupported AST node in parent traversal", node.pos)
      }

      // Update the parent map
      children.foreach { child =>
        parents.put(child, node)
        build(child)
      }
    }

    build(program)
    parents
  }

  /**
   * Given a program slice and the original program, start from the 'origin' AST nodes in the slice.
   * Then derive a set of AstNodes within the original program that would correspond to an *executable* slice, using
   * the rules implemented for each type of AstNode.
   * Thus, this function starts from the origin nodes and keeps the dependent Ast nodes, such that the result set of
   * nodes correspond to an executable subset of the original program.
   * This is implemented as a worklist algorithm, enqueuing each relevant node, then handling them one by one until the
   * queue becomes empty.
   * @param slice Set of Cfg nodes included in the program slice.
   * @param program The full original program.
   * @param parentMap Map that maps AstNodes to their parent node in the program.
   * @return The set of relevant nodes to keep in the program, derived from dependencies on the slice nodes.
   */
  def findRelevantNodes(program: Exp,
                        slice: Set[Node],
                        parentMap: util.IdentityHashMap[AstNode, AstNode]
                       ): Relevance = {
    val relevantNodes = mutable.Queue.empty[AstNode]
    val valueNeeded = util.Collections.newSetFromMap(
      new util.IdentityHashMap[AstNode, java.lang.Boolean]()
    )

    def enqueueParent(node: AstNode): Unit = {
      val parent = parentMap.get(node)
      if (parent != null) relevantNodes.enqueue(parent)
    }

    def enqueueExpValue(exp: Exp): Unit = {
      if (valueNeeded.add(exp)) {
        relevantNodes.enqueue(exp)

        exp match {
          case Ast.BlockExp(_, _, _, _, exps) =>
            exps.lastOption.foreach(enqueueExpValue)

          case Ast.IfThenElseExp(_, thenexp, elseexp) =>
            enqueueExpValue(thenexp)
            enqueueExpValue(elseexp)

          case _ =>
        }
      }
    }

    // A selected value-only CFG step means its source value really is needed.
    // A selected decision/effect node only requires its source structure.
    slice.foreach { node =>
      relevantNodes.enqueue(node.origin)
      node.valueOf.foreach(enqueueExpValue)
    }

    val declarations = Declarations.analyze(program)

    // Make an Identity-based Set, so that two different objects
    // such as VarExp("x") and VarExp("x") are not treated as being the same.
    val expandedSlice = util.Collections.newSetFromMap(
      new util.IdentityHashMap[AstNode, java.lang.Boolean]()
    )

    while (relevantNodes.nonEmpty) {
      val curr = relevantNodes.dequeue()
      curr match {
        case literal: Ast.Literal =>
          if (expandedSlice.add(literal)) enqueueParent(curr)
        case Ast.TupleExp(Nil) =>
          if (expandedSlice.add(curr)) enqueueParent(curr)
        case Ast.VarExp (x) =>
          if (expandedSlice.add(curr)) {
            enqueueParent(curr)
            val declNode = declarations(curr).node
            relevantNodes.enqueue(declNode)
          }
        case Ast.UnOpExp (op, exp) =>
          if (expandedSlice.add(curr)) {
            // A retained operator still executes even if its result is discarded.
            // Its normalized step supplies the dependencies of its operands.
            valueNeeded.add(curr)
            enqueueParent(curr)
            enqueueExpValue(exp)
          }
        case Ast.BinOpExp (leftexp, op, rightexp) =>
          if (expandedSlice.add(curr)) {
            valueNeeded.add(curr)
            enqueueParent(curr)
            enqueueExpValue(leftexp)
            enqueueExpValue(rightexp)
          }
        // TODO: If the variable x is irrelevant in the slice, then don't call enqueueExpValue(exp). Same for decls.
        case Ast.AssignmentExp (x, exp) =>
          if (expandedSlice.add(curr)) {
            enqueueParent(curr)
            val declNode = declarations(curr).node
            relevantNodes.enqueue(declNode)
            enqueueExpValue(exp)
          }
        case Ast.BlockExp (vals, vars, _, _, exps) =>
          if (expandedSlice.add(curr)) {
            enqueueParent(curr)
          }
        case Ast.CallExp(funexp, args) =>
          if (expandedSlice.add(curr)) {
            enqueueParent(curr)

            val defNode = declarations(funexp).node
            relevantNodes.enqueue(defNode)

            relevantNodes.enqueue(funexp)
            // enqueueExpValue(funexp)

            args.foreach(a => // TODO: optimization could be to remove unused parameters and args
              enqueueExpValue(a)
            )
          }
        case Ast.ValDecl(x, _, exp) =>
          if (expandedSlice.add(curr)) {
            enqueueParent(curr)
            enqueueExpValue(exp)
          }
        case Ast.VarDecl(x, _, exp) =>
          if (expandedSlice.add(curr)) {
            enqueueParent(curr)
            enqueueExpValue(exp)
          }
        case Ast.DefDecl(fun, params, optrestype, body) =>
          if (expandedSlice.add(curr)) {
            enqueueParent(curr)
            enqueueExpValue(body) // TODO: only keep function result if it's needed in program slice
          }
        case _: Ast.FunParam =>
          if (expandedSlice.add(curr)) {
            enqueueParent(curr)
          }
        case Ast.IfThenElseExp(condexp, thenexp, elseexp) =>
          if (expandedSlice.add(curr)) {
            enqueueParent(curr)
            relevantNodes.enqueue(condexp)
            enqueueExpValue(condexp)
          }
        case Ast.WhileExp(cond, body) =>
          if (expandedSlice.add(curr)) {
            enqueueParent(curr)
            relevantNodes.enqueue(cond)
            enqueueExpValue(cond)
            relevantNodes.enqueue(body)
          }
        case Ast.DoWhileExp(body, cond) =>
          if (expandedSlice.add(curr)) {
            enqueueParent(curr)
            relevantNodes.enqueue(cond)
            enqueueExpValue(cond)
            relevantNodes.enqueue(body)
          }
        case _: Ast.Dummy =>
        case _ => throw MiniScalaError("Unsupported AST node", curr.pos)
      }
    }

    Relevance(expandedSlice, valueNeeded)
  }

  /**
   * Keep effects of an unused branch, giving both arms the same Unit type.
   */
  private def discardResult(exp: Exp): Exp = {
    def returnsUnit(e: Exp): Boolean = e match {
      case Ast.TupleExp(Nil) | _: Ast.AssignmentExp => true
      case Ast.BlockExp(_, _, _, _, exps) => exps.lastOption.forall(returnsUnit)
      case Ast.IfThenElseExp(_, thenexp, elseexp) =>
        returnsUnit(thenexp) && returnsUnit(elseexp)
      case _ => false
    }

    // TODO: this also adds unit to the branch that is not removed. is correct to do ?
    if (returnsUnit(exp)) exp
    else {
      val unit = Ast.TupleExp(Nil).setPos(exp.pos)
      exp match {
        case block: Ast.BlockExp =>
          block.copy(exps = block.exps :+ unit).setPos(exp.pos)
        case _ =>
          Ast.BlockExp(Nil, Nil, Nil, Nil, List(exp, unit)).setPos(exp.pos)
      }
    }
  }

  /**
   * Given a set of relevant AstNodes from a program, then this function filters the program and
   * returns a new program that only includes the relevant nodes (and relevant values).
   * @param program The full program.
   * @param relevance A subset of AstNodes from the original program. This subset must result in a valid program.
   * @return A filtered version/subset of the original program.
   */
  def filterProgram(program: DeclOrExp, relevance: Relevance): Option[Exp] = {
    program match {
      case literal: Ast.Literal =>
        Some(literal).filter(relevance.nodes.contains)
      case e @ Ast.TupleExp(Nil) =>
        Some(e).filter(relevance.nodes.contains)
      case e : Ast.VarExp =>
        Some(e).filter(relevance.nodes.contains)
      case Ast.UnOpExp (op, exp) =>
        if (relevance.nodes.contains(program)) {
          val filteredExp = filterProgram(exp, relevance).get
          Some(Ast.UnOpExp(op, filteredExp).setPos(program.pos))
        }
        else
          None
      case Ast.BinOpExp (leftexp, op, rightexp) =>
        if (relevance.nodes.contains(program)) {
          val lfilteredExp = filterProgram(leftexp, relevance).get
          val rfilteredExp = filterProgram(rightexp, relevance).get
          Some(Ast.BinOpExp(lfilteredExp, op, rfilteredExp).setPos(program.pos))
        }
        else
          None
      case Ast.AssignmentExp (x, exp) =>
        if (relevance.nodes.contains(program)) {
          val filteredExp = filterProgram(exp, relevance).get
          Some(Ast.AssignmentExp(x, filteredExp).setPos(program.pos))
        }
        else
          None
      case Ast.BlockExp (vals, vars, defs, classes, exps) =>
        if (relevance.nodes.contains(program)) {
          // Filter val decls
          val filteredValOpts = vals.map(vdecl => {
            if (relevance.nodes.contains(vdecl)) {
              val filteredExp = filterProgram(vdecl.exp, relevance).get
              Some(Ast.ValDecl(vdecl.x, vdecl.opttype, filteredExp).setPos(vdecl.pos))
            }
            else
              None
          })
          val filteredVals = filteredValOpts.filter(opt => opt.nonEmpty).map(opt => opt.get)

          // Filter var decls
          val filteredVarOpts = vars.map(vdecl => {
            if (relevance.nodes.contains(vdecl)) {
              val filteredExp = filterProgram(vdecl.exp, relevance).get
              Some(Ast.VarDecl(vdecl.x, vdecl.opttype, filteredExp).setPos(vdecl.pos))
            }
            else
              None
          })
          val filteredVars = filteredVarOpts.filter(opt => opt.nonEmpty).map(opt => opt.get)

          // Filter function defs
          val filteredDefOpts = defs.map(funDef => {
            if (relevance.nodes.contains(funDef)) {
              val filteredBody = filterProgram(funDef.body, relevance).get
              Some(Ast.DefDecl(funDef.fun, funDef.params, funDef.optrestype, filteredBody).setPos(funDef.pos))
            }
            else
              None
          })
          val filteredDefs = filteredDefOpts.filter(opt => opt.nonEmpty).map(opt => opt.get)

          // Filter expressions
          val filteredExpOpts = exps.map(e => filterProgram(e, relevance))
          val filteredExps = filteredExpOpts.filter(opt => opt.nonEmpty).map(opt => opt.get)

          Some(Ast.BlockExp(filteredVals, filteredVars, filteredDefs, classes, filteredExps)
            .setPos(program.pos))
        }
        else
          None
      case call @ Ast.CallExp(funexp, args) =>
        if (relevance.nodes.contains(call)) {
          val filteredFun = filterProgram(funexp, relevance).get
          val filteredArgs = args.map(arg =>
            filterProgram(arg, relevance).get
          )
          Some(Ast.CallExp(filteredFun, filteredArgs).setPos(call.pos))
        }
        else
          None
      case Ast.IfThenElseExp(condexp, thenexp, elseexp) =>
        if (relevance.nodes.contains(program)) {
          val filteredCond = filterProgram(condexp, relevance).get

          def filterBranch(branch: Exp): Exp = {
            val filtered = filterProgram(branch, relevance)
            if (relevance.valueNeeded.contains(program)) filtered.get
            else {
              // An if always needs two syntactic arms, even when one has no
              // relevant effects. Empty blocks and trailing Unit discard values.
              val effects = filtered.getOrElse(
                Ast.BlockExp(Nil, Nil, Nil, Nil, Nil).setPos(branch.pos)
              )
              discardResult(effects)
            }
          }

          Some(Ast.IfThenElseExp(filteredCond, filterBranch(thenexp), filterBranch(elseexp))
            .setPos(program.pos))
        }
        else
          None
      case Ast.WhileExp(cond, body) =>
        if (relevance.nodes.contains(program)) {
          val filteredCond = filterProgram(cond, relevance).get
          val filteredBody = filterProgram(body, relevance).get
          Some(Ast.WhileExp(filteredCond, filteredBody))
        }
        else
          None
      case Ast.DoWhileExp(body, cond) =>
        if (relevance.nodes.contains(program)) {
          val filteredCond = filterProgram(cond, relevance).get
          val filteredBody = filterProgram(body, relevance).get
          Some(Ast.DoWhileExp(filteredBody, filteredCond))
        }
        else
          None
      case _ => throw MiniScalaError("Feature not supported in Slice2Ast yet", program.pos)
    }
  }

  /**
   * Reconstruct a valid executable program from a slice of the program.
   * @param slice Set of Cfg nodes included in the program slice.
   * @param program The full original program.
   * @return A valid executable program constructed from the slice.
   */
  def apply(slice: Set[Node], sdg: Sdg, program: Exp): Exp = {
    var cfgSlice = slice
    val parents = parentMap(program)
    var relevantAst = findRelevantNodes(program, cfgSlice, parents)

    // Expand relevant nodes using findRelevantNodes and SDG dependencies until a fixed point is reached.
    var changed = true
    while (changed) {
      val newCriteria = sdg.nodes.filter { node =>
        relevantAst.nodes.contains(node.origin) &&
          node.valueOf.forall(relevantAst.valueNeeded.contains) &&
          !cfgSlice.contains(node)
      }

      val expandedSlice =
        cfgSlice ++ newCriteria.flatMap { node =>
          Sdg.backwardsSlice(sdg, node)
        }

      changed = expandedSlice != cfgSlice
      cfgSlice = expandedSlice

      if (changed) {
        relevantAst = findRelevantNodes(program, cfgSlice, parents)
      }
    }

    filterProgram(program, relevantAst).getOrElse(Ast.TupleExp(Nil))
  }
}
