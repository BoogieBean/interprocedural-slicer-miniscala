package miniscala

import miniscala.Ast2Cfg.*

import java.io.{File, PrintWriter}
import java.util

/**
 * Output of source-level control-flow graphs in Graphviz dot format.
 */
object AstCfg2Dot {

  def convert(cfg: Graph, filename: String): Unit =
    convert(List("CFG" -> cfg), Set.empty[(Node, Node)], Set.empty[(Node, Node)], filename)

  def convert(cfgs: Cfgs, filename: String): Unit = {
    val functions = cfgs.functions.toList.sortBy { case (id, graph) =>
      (id.name, graph.program.pos.line, graph.program.pos.column)
    }
    val graphs = ("main" -> cfgs.main) :: functions.map { case (id, graph) =>
      val line = graph.program.pos.line
      val name = if (line > 0) s"function ${id.name} (line $line)" else s"function ${id.name}"
      name -> graph
    }
    convert(graphs, cfgs.callEdges, cfgs.afterCallEdges, filename)
  }

  private def convert(graphs: List[(String, Graph)],
                      callEdges: Set[(Node, Node)],
                      afterCallEdges: Set[(Node, Node)],
                      filename: String): Unit = {
    // Node indexes restart in each graph, so assign IDs across all graphs.
    val ids = util.IdentityHashMap[Node, String]()
    for ((_, cfg) <- graphs; n <- cfg.nodes)
      ids.put(n, s"n${ids.size() + 1}")

    for ((from, to) <- callEdges ++ afterCallEdges)
      require(ids.containsKey(from) && ids.containsKey(to),
        "An interprocedural edge refers to a node outside the exported CFGs")

    val pw = PrintWriter(File(filename))
    try {
      pw.println("digraph CFG {")
      pw.println(" node [shape=box,style=rounded,fontname=\"monospace\"];")
      if (callEdges.nonEmpty || afterCallEdges.nonEmpty) {
        pw.println(" label=\"Solid: local control flow. Dotted gray: call summary. Dashed blue/purple: call/return (match call-site labels).\";")
        pw.println(" labelloc=\"t\";")
      }
      for (((name, cfg), index) <- graphs.zipWithIndex) {
        pw.println(s" subgraph cluster_$index {")
        pw.println(s""" label="${label(name)}";""")
        for (n <- cfg.nodes) {
          val text = n match {
            case call: CallNode => s"call ${Unparser.unparse(call.astNode)}"
            case after: AfterCallNode => s"${after.result.x} = returned value"
            case returned: ReturnNode => s"return ${Unparser.unparse(returned.value)}"
            case _ => Unparser.unparse(n.astNode)
          }
          val pos = n.astNode.pos
          val tooltip = s"$n (line ${pos.line}, column ${pos.column})"
          pw.println(s""" ${ids.get(n)} [label="${label(text)}",tooltip="${label(tooltip)}"];""")
        }
        for (n <- cfg.nodes; successor <- cfg.succ.getOrElse(n, Set.empty[Node])) {
          val style = n match {
            case call: CallNode if successor eq call.after =>
              " [style=dotted,color=gray,label=\"summary\"]"
            case _ => ""
          }
          pw.println(s" ${ids.get(n)} -> ${ids.get(successor)}$style;")
        }
        pw.println(" }")
      }

      // Render only the interprocedural edges already stored in Cfgs.
      for ((from, to) <- callEdges.toList.sortBy { case (from, to) => (ids.get(from), ids.get(to)) }) {
        val site = ids.get(from)
        pw.println(s""" $site -> ${ids.get(to)} [style=dashed,color=blue,label="calls $site",constraint=false];""")
      }
      for ((from, to) <- afterCallEdges.toList.sortBy { case (from, to) => (ids.get(from), ids.get(to)) }) {
        val text = to match {
          case after: AfterCallNode if ids.containsKey(after.call) => s"returns ${ids.get(after.call)}"
          case _ => "returns"
        }
        pw.println(s""" ${ids.get(from)} -> ${ids.get(to)} [style=dashed,color=purple,label="${label(text)}",constraint=false];""")
      }
      pw.println("}")
    } finally {
      pw.close()
    }
  }

  private def label(s: String): String =
    s.replace("\\", "\\\\").replace("\"", "\\\"").replace("\r", "\\r").replace("\n", "\\n").replace("\t", "\\t")
}
