import com.google.ortools.Loader
import com.google.ortools.linearsolver.MPSolver
import com.google.ortools.linearsolver.MPVariable

// === Parsing ==================================================================

private sealed interface Instr {
  data class At(val name: String, val x: Int, val y: Int) : Instr
  data class Offset(val name: String, val dx: Int, val dy: Int, val from: String) : Instr
  data class Between(val name: String, val a: String, val b: String) : Instr
}

private val AT = Regex("""(\w+) is at (-?\d+),(-?\d+)""")
private val OFFSET = Regex("""(\w+) is ([+-]\d+),([+-]\d+) from (\w+)""")
private val BETWEEN = Regex("""(\w+) is between (\w+) and (\w+)""")

private fun parse(line: String): Instr =
  AT.matchEntire(line)?.destructured?.let { (n, x, y) -> Instr.At(n, x.toInt(), y.toInt()) }
    ?: OFFSET.matchEntire(line)?.destructured?.let { (n, dx, dy, f) ->
      Instr.Offset(n, dx.toInt(), dy.toInt(), f)
    }
    ?: BETWEEN.matchEntire(line)?.destructured?.let { (n, a, b) -> Instr.Between(n, a, b) }
    ?: error("bad line: $line")

// === Solving ==================================================================

private fun part1(lines: List<String>): String {
  val solver = MPSolver.createSolver("GLOP") ?: error("GLOP unavailable")
  val inf = MPSolver.infinity()
  val vars = mutableMapOf<String, MPVariable>()
  val v = { name: String -> vars.getOrPut(name) { solver.makeNumVar(-inf, inf, name) } }

  for (instr in lines.map(::parse)) {
    when (instr) {
      is Instr.At -> {
        val (name, x, y) = instr
      }
      is Instr.Offset -> {
        val (name, dx, dy) = instr
      }
      is Instr.Between -> {
        val (name, a, b) = instr
      }
    }
    // TODO: add constraints per Instr variant
    // e.g. 1*a - 1*b == 3:
    //   val c = solver.makeConstraint(3.0, 3.0)
    //   c.setCoefficient(v("a"), 1.0)
    //   c.setCoefficient(v("b"), -1.0)
  }

  check(solver.solve() == MPSolver.ResultStatus.OPTIMAL) { "no solution" }
  // TODO: read v(...).solutionValue() and format as "x,y"
  return ""
}

fun main() {
  Loader.loadNativeLibraries()

  val testLines = readInput("inputs/day7.sample.txt")
  check(part1(testLines) == "10185,13797")

  val lines = readInput("inputs/day7.txt")
  println("Part 1: ${part1(lines)}")
}
