package miniscala

import miniscala.Ast.*
import org.scalatest.funsuite.AnyFunSuite

class IrTest extends AnyFunSuite {
  test("flattens nested blocks in evaluation order") {
    // { val x = { val y = 1; y }; x }
    //val program = Parser.parse("{ val x = { val y = 1; y }; x }")
    val yDecl = ValDecl("y", None, IntLit(1))
    val yRead = VarExp("y")
    val innerBlock = BlockExp(List(yDecl), Nil, Nil, Nil, List(yRead))
    val xDecl = ValDecl("x", None, innerBlock)
    val xRead = VarExp("x")
    val program = BlockExp(List(xDecl), Nil, Nil, Nil, List(xRead))

    val normalized = Ir.translate(program)

    assert(normalized.mainSteps == List(
      Ir.Simple(yDecl, yDecl),
      Ir.Simple(ValDecl("x", None, yRead), xDecl),
      Ir.Simple(xRead, xRead, Some(xRead))
    ), "Nested blocks should be flattened in evaluation order")
    assert(normalized.functions.isEmpty, "No function bodies should be generated")
  }


}
