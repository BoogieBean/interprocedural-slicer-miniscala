package miniscala

import miniscala.Ast2Cfg.*

import java.io.{File, PrintWriter}
import java.util

/**
  * Output of a source-level control-flow graph in Graphviz dot format.
  */
object AstCfg2Dot {

  def convert(cfg: Graph, filename: String): Unit = {
    val ids = util.IdentityHashMap[Node, String]()
    for (n <- cfg.nodes)
      ids.put(n, s"n${ids.size() + 1}")

    val pw = PrintWriter(File(filename))
    try {
      pw.println("digraph CFG {")
      pw.println(" node [shape=box,style=rounded,fontname=\"monospace\"];")
      for (n <- cfg.nodes) {
        val text = Unparser.unparse(n.astNode)
        val pos = n.astNode.pos
        val tooltip = s"statement ${n.index} (line ${pos.line}, column ${pos.column})"
        pw.println(s""" ${ids.get(n)} [label="${label(text)}",tooltip="${label(tooltip)}"];""")
      }
      for (n <- cfg.nodes; successor <- cfg.succ.getOrElse(n, Set.empty[Node]))
        pw.println(s" ${ids.get(n)} -> ${ids.get(successor)};")
      pw.println("}")
    } finally {
      pw.close()
    }
  }

  private def label(s: String): String =
    s.replace("\\", "\\\\").replace("\"", "\\\"").replace("\r", "\\r").replace("\n", "\\n").replace("\t", "\\t")
}
