private fun possible(line: String, window_length: Int): Boolean {
    fun is_similarish(acc: CharArray, part: String) {

    }
    var window = line.take(window_length).toCharArray()

    // Check that every window of 5 aligns
    line.chunk(window_length).all {

    }
}
private fun part1(grid: List<String>): Int {

}

private fun part2(grid: List<List<Char>>): Int {

}

fun main() {
    val testLines = readInput("inputs/day4.sample.txt")
    println("Part 1: ${part1(lines)}")
    println("Part 2: ${part2(lines)}")
}
