// === Parsing ==================================================================

private data class Params(val seed: String, val start: Int, val length: Int)

private fun parse(lines: List<String>): Params {
  val fields = lines.filter { ':' in it }.associate { line ->
    line.substringBefore(':').trim() to line.substringAfter(':').trim()
  }
  return Params(
    seed = fields.getValue("Seed"),
    start = fields.getValue("Password start").toInt(),
    length = fields.getValue("Password length").toInt(),
  )
}

// === Solving ==================================================================

private fun part1(lines: List<String>): String {
  val (seed, start, length) = parse(lines)
  val end = start - 1 + length
  val text = StringBuilder(seed)
  generateSequence(1) { it + 1 }
    .takeWhile { text.length < end }
    .forEach { n -> text.append(text.substring(n - 1, 2 * n - 1).reversed()) }
  return text.substring(start - 1, end)
}

fun main() {
  val testLines = readInput("inputs/day8.sample.txt")
  check(part1(testLines) == "dceacbed")

  val lines = readInput("inputs/day8.txt")
  println("Part 1: ${part1(lines)}")
}
