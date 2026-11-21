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
      // A graph label stays in the top-left corner without adding CFG nodes.
      pw.println(""" graph [labelloc=t,labeljust=l,fontname="monospace",fontsize=11,label=<
        |  <TABLE BORDER="1" CELLBORDER="0" CELLSPACING="0" CELLPADDING="5" BGCOLOR="white">
        |    <TR><TD COLSPAN="3" ALIGN="LEFT"><B>Edge types</B></TD></TR>
        |    <TR>
        |      <TD ALIGN="LEFT">Data</TD>
        |      <TD><FONT COLOR="blue">&#9472;&#9472;&#9472;&#9472;&#9654;</FONT></TD>
        |    </TR>
        |    <TR>
        |      <TD ALIGN="LEFT">Control</TD>
        |      <TD><FONT COLOR="red">&#9476;&#9476;&#9476;&#9476;&#9654;</FONT></TD>
        |    </TR>
        |    <TR>
        |      <TD ALIGN="LEFT">Declaration</TD>
        |      <TD><FONT COLOR="gray">&#183; &#183; &#183; &#183; &#9654;</FONT></TD>
        |    </TR>
        |  </TABLE>
        |>];""".stripMargin)
      pw.println(" node [shape=box,style=rounded,fontname=\"monospace\"];")
      for (n <- pdg.nodes) {
        val text = Unparser.unparse(n.astNode) //n.index.toString + ": " + Unparser.unparse(n.astNode)
        val pos = n.astNode.pos
        val tooltip = s"statement ${n.index} (line ${pos.line}, column ${pos.column})"
        pw.println(s""" ${ids.get(n)} [label="${label(text)}",tooltip="${label(tooltip)}"];""")
      }
      for (edge <- pdg.edges) {
        val style = edge match {
          case _: DataflowEdge => " [color=blue]" //" [label=\"d\",color=blue]"
          case _: ControlflowEdge => " [color=red,style=dashed]" //" [label=\"c\",color=red,style=dashed]"
          case _: DeclarationEdge => " [color=gray,style=dotted]" //" [label=\"decl\",color=gray,style=dotted]"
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
