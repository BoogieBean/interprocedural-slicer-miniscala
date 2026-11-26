package miniscala

/**
  * Handles the command-line options and the name of the MiniScala source file.
  */
object Options {

  val usage: String =
    """
      |Usage: miniscala [options] <filename>
      |
      |Options:
      |
      |  (none)     only parse the program
      |  -unparse   parse and unparse the program
      |  -run       parse and run the program
      |  -types     parse and type-check the program
      |  -trace     trace when running
      |  -ir        translate to intermediate representation and print it
      |  -cfg       output control-flow graphs in Graphviz dot format
      |  -pdg       output the main program dependence graph in Graphviz dot format
      |  -sdg       output the system dependence graph in Graphviz dot format
      |  -pdgSlice  output the result of the backwards traversal
      |  -sdgSlice  output the result of the 2 phase backwards traversal
    """.stripMargin

  var unparse = false

  var run = false

  var types = false

  var trace = false

  var ir = false

  var cfg = false

  var pdg = false

  var sdg = false

  var pdgSlice = false
  
  var sdgSlice = false

  var file: Option[String] = None

  /**
    * Reads the command-line arguments.
    */
  def read(args: Array[String]): Unit = {
    for (arg <- args) {
      if (arg.startsWith("-")) {
        arg match {
          case "-unparse" => unparse = true
          case "-run" => run = true
          case "-types" => types = true
          case "-trace" => trace = true
          case "-ir" => ir = true
          case "-cfg" => cfg = true
          case "-pdg" => pdg = true
          case "-sdg" => sdg = true
          case "-pdgSlice" => pdgSlice = true
          case "-sdgSlice" => sdgSlice = true
          case _ =>
            throw OptionsError(s"Error: option not recognized: $arg")
        }
      } else {
        if (file.isDefined)
          throw OptionsError("Error: cannot process more than one file")
        file = Some(arg)
      }
    }
    if (file.isEmpty)
      throw OptionsError("Error: file name missing")
  }

  /**
    * Exception thrown in case of illegal command-line arguments.
    */
  class OptionsError(msg: String) extends Exception(msg)
}
