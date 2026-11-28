package miniscala

import miniscala.parser.Parser

object Main {

  /**
    * The main entry of MiniScala.
    */
  def main(args: Array[String]): Unit = {
    try {
      // read the command-line arguments
      Options.read(args)
      val file = Options.file.get

        // parse the program
        val program = Parser.parse(Parser.readFile(file))

        // unparse the program, if enabled
        if (Options.unparse)
          println(Unparser.unparse(program))

        // type check the program, if enabled
        if (Options.types) {
          val initialTypeEnv = TypeChecker.makeInitialTypeEnv(program)
          TypeChecker.typeCheck(program, initialTypeEnv, Map())
        }

        // execute the program, if enabled
        if (Options.run) {
          val initialEnv = Interpreter.makeInitialEnv(program)
          time {
            val (result, _) = Interpreter.eval(program, initialEnv, Map(), Map())
            println(s"Output: ${Interpreter.valueToString(result)}")
          }
        }

        // translate to the intermediate representation and build control-flow graphs, if enabled
        if (Options.ir) {
          val ir = Ir.translate(program)
          // print(Ir.format(ir)) TODO: make format function for the intermediate representation
        }

        if (Options.cfg) {
          val outfile = (if (file.endsWith(".s")) file.substring(0, file.length - 2) else file) + ".cfg.dot"
          AstCfg2Dot.convert(Ast2Cfg(program), outfile)
          println(s"Control-flow graphs written to $outfile")
        }

        if (Options.pdg) {
          val cfg = Ast2Cfg(program)
          val pdg = Pdg(cfg.main)
          val outfile = (if (file.endsWith(".s")) file.substring(0, file.length - 2) else file) + ".pdg.dot"
          Pdg2Dot.convert(pdg, outfile)
          println(s"Program dependence graph written to $outfile")
        }

        if (Options.pdgSlice) {
          val cfg = Ast2Cfg(program)
          val pdg = Pdg(cfg.main)
          val slice = Pdg.backwardSlice(pdg, pdg.exit)

          // val slicedProgram = SourceSlice.toProgram(cfg, pdg, slice)
          // println(Unparser.unparse(slicedProgram))

           pdg.nodes.filter(slice.contains).foreach { node =>
            println(s"${node.astNode.pos}  ${node.astNode}")
          }
        }

        if (Options.sdg) {
          val sdg = Sdg(Ast2Cfg(program))
          val outfile = (if (file.endsWith(".s")) file.substring(0, file.length - 2) else file) + ".sdg.dot"
          Sdg2Dot.convert(sdg, outfile)
          println(s"System dependence graph written to $outfile")
        }

        if (Options.sdgSlice) {
          val sdg = Sdg(Ast2Cfg(program))
          val slice = Sdg.backwardsSlice(sdg, sdg.mainPdg.exit)

          sdg.nodes.filter(slice.contains).foreach { node =>
            println(s"${node.astNode.pos}  ${node.astNode}")
          }

          println("\n Corresponding executable program: \n")
          println(Unparser.unparse(Slice2Ast(slice, sdg, program)))
        }
    } catch { // report all errors to the console
      case e: Options.OptionsError =>
        println(e.getMessage)
        println(Options.usage)
      case e: MiniScalaError =>
        println(e.getMessage)
    }
  }

  def time(block: => Unit): Unit = {
    val t0 = System.nanoTime()
    block
    val t1 = System.nanoTime()
    println("Elapsed time: " + (t1 - t0)/1000000 + "ms")
  }
}
