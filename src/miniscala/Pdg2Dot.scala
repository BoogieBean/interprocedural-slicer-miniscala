package miniscala

import miniscala.Ast2Cfg.Node
import miniscala.Pdg.*

import java.io.{File, PrintWriter}
import java.util

/**
  * Output of a source-level program dependence graph in Graphviz dot format.
  */
object Pdg2Dot {

  def convert(pdg: Pdg, filename: String): Unit = {
    val ids = util.IdentityHashMap[Node, String]()
    for (n <- pdg.nodes)
      ids.put(n, s"n${ids.size() + 1}")

    val pw = PrintWriter(File(filename))
    try {
      pw.println("digraph PDG {")
      pw.println(" node [shape=box,style=rounded,fontname=\"monospace\"];")
      for (n <- pdg.nodes) {
        val text = n.index.toString + ": " + Unparser.unparse(n.astNode)
        val pos = n.astNode.pos
        val tooltip = s"statement ${n.index} (line ${pos.line}, column ${pos.column})"
        pw.println(s""" ${ids.get(n)} [label="${label(text)}",tooltip="${label(tooltip)}"];""")
      }
      for (edge <- pdg.edges) {
        val style = edge match {
          case _: DataflowEdge => " [label=\"data\",color=blue]"
        }
        pw.println(s" ${ids.get(edge.from)} -> ${ids.get(edge.to)}$style;")
      }
      pw.println("}")
    } finally {
      pw.close()
    }
  }

  private def label(s: String): String =
    s.replace("\\", "\\\\").replace("\"", "\\\"").replace("\r", "\\r").replace("\n", "\\n").replace("\t", "\\t")
}
