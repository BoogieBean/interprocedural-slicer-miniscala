package miniscala

import miniscala.Ast2Cfg.{AfterCallNode, CallNode, Node, ReturnNode}
import miniscala.Pdg.{ControlflowEdge, DataflowEdge, DeclarationEdge, Edge}
import miniscala.Sdg.{CallEdge, InNode, OutNode, ReturnEdge, Sdg, StartNode, SummaryEdge}

import java.io.{File, PrintWriter}
import java.util

/**
  * Output of a system dependence graph in Graphviz dot format.
  */
object Sdg2Dot {

  def convert(sdg: Sdg, filename: String): Unit = {
    // Indices can repeat across functions and synthetic nodes, so use object identity.
    val ids = util.IdentityHashMap[Node, String]()
    val nodes = sdg.nodes.filter { n =>
      if (ids.containsKey(n)) false
      else {
        ids.put(n, s"n${ids.size() + 1}")
        true
      }
    }

    // Export only edges stored in the SDG; do not infer any links from its PDGs or calls.
    val storedEdges = sdg.succ.valuesIterator.flatten.toSet.toList
    for (edge <- storedEdges)
      require(ids.containsKey(edge.from) && ids.containsKey(edge.to),
        "An SDG edge refers to a node outside sdg.nodes")
    val edges = storedEdges.sortBy { edge =>
      (ids.get(edge.from), ids.get(edge.to), edge.getClass.getSimpleName)
    }

    val pw = PrintWriter(File(filename))
    try {
      pw.println("digraph SDG {")
      pw.println(""" graph [labelloc=t,labeljust=l,fontname="monospace",fontsize=11,label=<
        |  <TABLE BORDER="1" CELLBORDER="0" CELLSPACING="0" CELLPADDING="5" BGCOLOR="white">
        |    <TR><TD COLSPAN="2" ALIGN="LEFT"><B>Edge types</B></TD></TR>
        |    <TR><TD ALIGN="LEFT">Data</TD><TD><FONT COLOR="blue">&#9472;&#9472;&#9472;&#9472;&#9654;</FONT></TD></TR>
        |    <TR><TD ALIGN="LEFT">Control</TD><TD><FONT COLOR="red">&#9476;&#9476;&#9476;&#9476;&#9654;</FONT></TD></TR>
        |    <TR><TD ALIGN="LEFT">Declaration</TD><TD><FONT COLOR="gray">&#183; &#183; &#183; &#183; &#9654;</FONT></TD></TR>
        |    <TR><TD ALIGN="LEFT">Call</TD><TD><FONT COLOR="darkgreen">&#9473;&#9473;&#9473;&#9473;&#9654;</FONT></TD></TR>
        |    <TR><TD ALIGN="LEFT">Return</TD><TD><FONT COLOR="purple">&#9476;&#9476;&#9476;&#9476;&#9654;</FONT></TD></TR>
        |  </TABLE>
        |>];""".stripMargin)
      pw.println(" node [shape=box,style=rounded,fontname=\"monospace\"];")
      for (n <- nodes) {
        val text = s"${n.index}: ${nodeText(n)}"
        val tooltip = n match {
          case _: StartNode | _: OutNode => s"${n.getClass.getSimpleName}, index ${n.index}"
          case _ =>
            val pos = n.astNode.pos
            s"${n.getClass.getSimpleName}, index ${n.index} (line ${pos.line}, column ${pos.column})"
        }
        pw.println(s""" ${ids.get(n)} [label="${label(text)}",tooltip="${label(tooltip)}"];""")
      }
      for (edge <- edges)
        pw.println(s" ${ids.get(edge.from)} -> ${ids.get(edge.to)}${edgeStyle(edge)};")
      pw.println("}")
    } finally {
      pw.close()
    }
  }

  private def nodeText(n: Node): String = n match {
    case _: StartNode => "start"
    case in: InNode => s"in: ${Unparser.unparse(in.astNode)}"
    case _: OutNode => "out"
    case call: CallNode => s"call ${Unparser.unparse(call.astNode)}"
    case after: AfterCallNode => s"${after.result.x} = returned value"
    case returned: ReturnNode => s"return ${Unparser.unparse(returned.value)}"
    case _ => Unparser.unparse(n.astNode)
  }

  private def edgeStyle(edge: Edge): String = edge match {
    case _: DataflowEdge => " [color=blue]"
    case _: ControlflowEdge => " [color=red,style=dashed]"
    case _: DeclarationEdge => " [color=gray,style=dotted]"
    case _: CallEdge => " [color=darkgreen,style=bold]"
    case _: ReturnEdge => " [color=purple,style=dashed]"
    case _: SummaryEdge => " [color=hotpink,style=dotted]"
    case _ => " [color=black]"
  }

  private def label(s: String): String =
    s.replace("\\", "\\\\").replace("\"", "\\\"").replace("\r", "\\r").replace("\n", "\\n").replace("\t", "\\t")
}
