package miniscala

import miniscala.Ast.*

import java.util
import scala.collection.mutable

/**
  * Intermediate representation of MiniScala programs.
  *
  * The IR is a tuple of the Steps of the main program, and a list of function bodies.
  * Each function becomes a flat list of Steps.
  * Each declaration gets a unique variable, so that scoping is preserved.
  * See Ast2Cfg.scala for the control-flow graphs built from this representation.
  */
object Ir {

  /**
   * Steps of the MiniScala program. Simple lines/statements such as (val x = 0) is a single step,
   * as well as function calls, "return" statements in functions, and branches (if, while, do-while, match).
   */
  sealed trait Step

  // valueOf marks steps that only compute/carry a source value. Source writes
  // have no such marker and remain relevant independently of their Unit result.
  case class Simple(code: DeclOrExp,
                     origin: AstNode,
                     valueOf: Option[Exp] = None) extends Step

  case class Branch(condition: Exp,
                    thenSteps: List[Step],
                    elseSteps: Option[List[Step]],
                    doBranch: Boolean,
                    origin: AstNode = Ast.getDummy) extends Step

  case class Call(function: FunctionId,
                  arguments: List[Exp],
                  result: Exp,
                  origin: AstNode) extends Step

  case class Return(value: Exp,
                    origin: AstNode,
                    valueOf: Option[Exp] = None) extends Step

  class FunctionId(val name: Ast.Id)

  class FunctionBody(
                      val id: FunctionId,
                      val parameters: List[Ast.Id],
                      val steps: List[Step],
                      val origin: Ast.Exp,
                      val decl: Ast.DefDecl
                    )

  /**
   * A fully normalized MiniScala program is represented as the Steps of the 'main' expression,
   * as well as a list of all the function bodies of the program.
   */
  class NormalizedProgram(
                            val mainSteps: List[Step],
                            val functions: List[FunctionBody]
                          )

  case class NormalizedValue(
                         code: Exp,
                         origin: Exp
                       )
  /**
   * Flattens the program into statements/steps in evaluation order.
   * A block's final expression is substituted into the enclosing expression. (i.e., blocks are normalized)
   * The result is a CFG statement sequence, not a parser-valid block: vals and
   * vars may be interleaved. Names are made unique when scopes would collide.
   */
  def translate(program: Exp): NormalizedProgram = {
    type Env = Map[Ast.Id, Ast.Id]
    type FunEnv = Map[Ast.Id, FunctionId]
    val functionBodies =
      scala.collection.mutable.ListBuffer.empty[FunctionBody]

    /*
    ValDecl("x", None, VarExp("y"))
    |- "x"          -> Set("x")
    |- None         -> Set()
    |- VarExp("y")
        |- "y"      -> Set("y")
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

    // Used to make unique variable names for declarations, parameters, etc.
    def declare(name: String): String = {
      if (used.contains(name)) fresh(name)
      else {
        used += name
        name
      }
    }

    // Used when making new ast nodes for temp operations or normalized operations
    def at[T <: AstNode](node: T, original: AstNode): T =
      node.setPos(original.pos)

    // Checks what variables are written to in a step
    def writes(step: Step): Set[Ast.Id] = step match {
      case Simple(code, _, _) =>
        writesAst(code)

      case Branch(condition, thenSteps, elseSteps, _, _) =>
        val conditionWrites = writesAst(condition)
        val thenWrites = thenSteps.flatMap(s => writes(s)).toSet


        val elseWrites = elseSteps match {
          case None => Set.empty[Ast.Id]
          case Some(v) => v.flatMap(s => writes(s)).toSet
        }

        conditionWrites ++ thenWrites ++ elseWrites

      case Return(value, _, _) =>
        writesAst(value)

      case Call(_, args, result, _) =>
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

    def isLoopResult(value: NormalizedValue): Boolean =
      (value.code, value.origin) match {
        case (Ast.TupleExp(Nil), _: Ast.WhileExp) => true
        case (Ast.TupleExp(Nil), _: Ast.DoWhileExp) => true
        case (Ast.TupleExp(Nil), _: Ast.AssignmentExp) => true
        case _ => false
      }

    def discardedValueSteps(value: Option[NormalizedValue]): List[Step] =
      value.filterNot(isLoopResult).toList.map { v =>
        Simple(v.code, v.origin, Some(v.origin))
      }

    // Return statements to execute first, followed by the remaining value expression.
    def expression(exp: Exp, env: Env, funEnv: FunEnv): (List[Step], Option[NormalizedValue]) = exp match {
      case literal: Ast.Literal =>
        (Nil, Some(NormalizedValue(literal, literal)))
      case Ast.VarExp(x) =>
        val value = at(Ast.VarExp(env.getOrElse(x, x)), exp)
        (Nil, Some(NormalizedValue(value, exp)))
      case Ast.TupleExp(Nil) =>
        (Nil, Some(NormalizedValue(exp, exp))) // Unit, also the result of an empty block.
      case Ast.UnOpExp(op, arg) =>
        val (before, argVal) = expression(arg, env, funEnv)
        val value = at(Ast.UnOpExp(op, argVal.get.code), exp)
        (before, Some(NormalizedValue(value, exp)))
      case Ast.AssignmentExp(x, rhs) =>
        val (before, rhsVal) = expression(rhs, env, funEnv)
        val value = rhsVal.getOrElse {
          throw IrError("Assignment rhs must be a value", rhs)
        }
        val assignment = at(Ast.AssignmentExp(env.getOrElse(x, x), value.code), exp)
        (before :+ Simple(assignment, exp),
          Some(NormalizedValue(at(Ast.TupleExp(Nil), exp), exp)))
      case Ast.BinOpExp(left, Ast.AndAndBinOp(), right) =>
        val (leftBefore, leftValue) = expression(left, env, funEnv)
        val (rightBefore, rightValue) = expression(right, env, funEnv)

        val resultName = fresh("andResult")
        val result = at(Ast.VarExp(resultName), exp)

        // Store a branch's value in the shared result temporary.
        def assignResult(value: Exp, source: Exp): Step =
          Simple(
            at(Ast.AssignmentExp(resultName, value), source),
            source,
            Some(source)
          )

        val rhs = rightValue.get

        val branch = Branch(
          condition = leftValue.get.code,

          // Only evaluate the right operand when the left operand is true.
          thenSteps =
            rightBefore :+ assignResult(rhs.code, rhs.origin),

          // Otherwise, the result is false without evaluating the right operand.
          elseSteps = Some(List(
            assignResult(at(Ast.BoolLit(false), exp), exp)
          )),

          doBranch = false,
          origin = exp
        )

        // Evaluate the left operand, select a branch, then expose its result.
        (
          leftBefore ++ List(branch),
          Some(NormalizedValue(result, exp))
        )
      case Ast.BinOpExp(left, Ast.OrOrBinOp(), right) =>
        val (leftBefore, leftValue) = expression(left, env, funEnv)
        val (rightBefore, rightValue) = expression(right, env, funEnv)

        val resultName = fresh("orResult")
        val result = at(Ast.VarExp(resultName), exp)

        // Store a branch's value in the shared result temporary.
        def assignResult(value: Exp, source: Exp): Step =
          Simple(
            at(Ast.AssignmentExp(resultName, value), source),
            source,
            Some(source)
          )

        val rhs = rightValue.get

        val branch = Branch(
          condition = leftValue.get.code,

          // Left is true: the result is true without evaluating the right operand.
          thenSteps = List(
            assignResult(at(Ast.BoolLit(true), exp), exp)
          ),

          // Left is false: evaluate the right operand and use its result.
          elseSteps = Some(
            rightBefore :+ assignResult(rhs.code, rhs.origin)
          ),

          doBranch = false,
          origin = exp
        )

        // Evaluate the left operand, select a branch, then expose its result.
        (
          leftBefore ++ List(branch),
          Some(NormalizedValue(result, exp))
        )
      case Ast.BinOpExp(left, op, right) =>
        val (leftBefore, leftValue) = expression(left, env, funEnv)
        val (rightBefore, rightValue) = expression(right, env, funEnv)

        val shortCircuit = op.isInstanceOf[Ast.AndAndBinOp] || op.isInstanceOf[Ast.OrOrBinOp]
        if (shortCircuit && rightBefore.nonEmpty)
          // Hoisting the right operand would execute it unconditionally
          throw IrError(s"Unsupported feature: $exp", exp)

        val canDelayLeft = leftValue match {
          case Some(NormalizedValue(_: Ast.Literal, _)) => true
          //case Some(NormalizedValue(Ast.VarExp(x), _)) =>
            // If the rhs writes to a variable that lhs uses, then we need to execute lhs first.
            // Thus, we wouldn't be able to delay it.
            // The line below does not support if a function call changes what the left variable uses.
            //!rightBefore.exists(s => writes(s).contains(x))
          case _ => false
        }
        if (rightBefore.nonEmpty && !canDelayLeft) {
          // Save the left value before executing statements from the right operand.
          val name = fresh("temp")
          val saveLeft = Simple(at(Ast.ValDecl(name, None, leftValue.get.code), left), left, Some(left))
          val read = at(Ast.VarExp(name), left)
          val binopValue = at(Ast.BinOpExp(read, op, rightValue.get.code), exp)
          (leftBefore ++ List(saveLeft) ++ rightBefore,
            Some(NormalizedValue(binopValue, exp)))
        } else {
          val binopValue = at(Ast.BinOpExp(leftValue.get.code, op, rightValue.get.code), exp)
          (leftBefore ++ rightBefore, Some(NormalizedValue(binopValue, exp)))
        }
      case Ast.BlockExp(vals, vars, defs, classes, exps) =>
        if (classes.nonEmpty)
          throw IrError(s"Unsupported feature: $exp", exp)

        val before = List.newBuilder[Step]

        var localEnv = env
        var localFunEnv = funEnv

        // For each variable declaration, update environment,
        // and remove the declared variables from the function environment (names become overwritten).
        // See 'test_function_env.s' for an example.
        for (decl <- vals ++ vars) {
          val (statements, updatedEnv) = declaration(decl, localEnv, localFunEnv)
          before ++= statements
          localEnv = updatedEnv
          localFunEnv = localFunEnv -- Vars.declaredVars(decl)
        }

        // Register every sibling function in this block before processing the function bodies.
        val registeredFuns = defs.map { d =>
          d -> new FunctionId(d.fun)
        }

        localFunEnv =
          funEnv ++ registeredFuns.map { case (d, id) =>
            d.fun -> id
          }

        // Normalize bodies separately from the enclosing block's steps.
        for ((funDecl, funId) <- registeredFuns) {
          var bodyEnv = localEnv

          // Map parameters to their new names
          val parameterNames = funDecl.params.map { parameter =>
            val uniqueName = declare(parameter.x)
            bodyEnv = bodyEnv.updated(parameter.x, uniqueName)
            uniqueName
          }

          val (bodySteps, bodyValue) =
            expression(funDecl.body, bodyEnv, localFunEnv)

          val result = bodyValue.getOrElse {
            throw new IrError(
              "Function body must produce a normalized result",
              funDecl.body
            )
          }

          functionBodies += FunctionBody(
            funId,
            parameterNames,
            bodySteps :+ Return(result.code, result.origin, Some(result.origin)),
            funDecl.body,
            funDecl
          )
        }

        // All expressions except the last has to go in the before list
        for (e <- exps.dropRight(1)) {
          val (statements, value) = expression(e, localEnv, localFunEnv)
          before ++= statements
          before ++= discardedValueSteps(value)
        }
        exps.lastOption match {
          case Some(last) =>
            val (statements, value) = expression(last, localEnv, localFunEnv)
            (before.result() ++ statements, value)
          case None =>
            val value = at(Ast.TupleExp(Nil), exp)
            (before.result(), Some(NormalizedValue(value, exp)))
        }
      case Ast.IfThenElseExp(condexp, thenexp, elseexp) =>
        val (condbefore, condval) = expression(condexp, env, funEnv)
        val (thenbefore, thenval) = expression(thenexp, env, funEnv)
        val (elsebefore, elseval) = expression(elseexp, env, funEnv)

        val resultName = fresh("ifResult")
        val result = at(Ast.VarExp(resultName), exp)

        def assignResult(value: NormalizedValue): Step =
          Simple(
            at(Ast.AssignmentExp(resultName, value.code), value.origin),
            value.origin,
            Some(value.origin)
          )

        val branch = Branch(
          condval.get.code,
          thenbefore :+ assignResult(thenval.get),
          Some(elsebefore :+ assignResult(elseval.get)),
          doBranch = false,
          origin = exp
        )

        (condbefore ++ List(branch), Some(NormalizedValue(result, exp)))
      case Ast.WhileExp(cond, body) =>
        val (condbefore, condval) = expression(cond, env, funEnv)
        val (bodybefore, bodyval) = expression(body, env, funEnv)

        val branch = Branch(
          condval.get.code,
          bodybefore ++ discardedValueSteps(bodyval) ++ condbefore,
          None,
          doBranch = false
        )

        (condbefore ++ List(branch), Some(NormalizedValue(at(Ast.TupleExp(Nil), exp), exp)))
      case Ast.DoWhileExp(body, cond) =>
        val (bodybefore, bodyval) = expression(body, env, funEnv)
        val (condbefore, condval) = expression(cond, env, funEnv)

        val branch = Branch(
          condval.get.code,
          bodybefore ++ discardedValueSteps(bodyval) ++ condbefore,
          None,
          doBranch = true
        )

        (branch :: condbefore, Some(NormalizedValue(at(Ast.TupleExp(Nil), exp), exp)))
      case Ast.CallExp(Ast.VarExp(name), args) =>
        val function = funEnv.getOrElse(
          name,
          throw IrError(
            s"Unsupported call: '$name' is not a directly declared function in scope",
            exp
          )
        )

        val before = List.newBuilder[Step]
        val arguments = args.map { arg =>
          val (argBefore, argValue) = expression(arg, env, funEnv)
          before ++= argBefore
          val value = argValue.getOrElse {
            throw IrError("Argument must produce a normalized value", arg)
          }

          // Evaluate this argument before any effects from later arguments.
          val name = fresh("argument")
          before += Simple(at(Ast.ValDecl(name, None, value.code), arg), arg, Some(arg))
          at(Ast.VarExp(name), arg)
        }

        val result = at(Ast.VarExp(fresh("callResult")), exp)
        before += Call(function, arguments, result, exp)
        (before.result(), Some(NormalizedValue(result, exp)))


      case _ => throw IrError(s"Unsupported feature: $exp", exp)
    }

    def declaration(decl: Ast.Decl, env: Env, funEnv: FunEnv): (List[Step], Env) = {
      val (name, opttype, rhs) = decl match {
        case Ast.ValDecl(x, t, e) => (x, t, e)
        case Ast.VarDecl(x, t, e) => (x, t, e)
        case _ => throw IrError(s"Unsupported feature: $decl", decl)
      }
      // Resolve the initializer before introducing the declaration into scope.
      val (before, value) = expression(rhs, env, funEnv)
      val uniqueName = declare(name)
      val binding = decl match {
        case _: Ast.ValDecl => at(Ast.ValDecl(uniqueName, opttype, value.get.code), decl)
        case _ => at(Ast.VarDecl(uniqueName, opttype, value.get.code), decl)
      }
      (before ++ List(Simple(binding, decl)), env + (name -> uniqueName))
    }

    val (before, value) =
      expression(program, Map.empty, Map.empty)

    val result = value.getOrElse {
      throw new IrError(
        "Program must produce a normalized result",
        program
      )
    }

    NormalizedProgram(
      before :+ Simple(result.code, result.origin, Some(result.origin)),
      functionBodies.toList
    )
  }

  /**
    * Exception thrown in case of errors found while building the intermediate representation.
    */
  class IrError(msg: String, node: AstNode) extends MiniScalaError(msg, node.pos)
}
