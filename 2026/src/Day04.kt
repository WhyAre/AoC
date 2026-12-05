private fun possible(line: String, window_length: Int): Boolean {
    var window = line.take(window_length).toCharArray()

    // Check that every window of k aligns
    for (chunk in line.chunked(window_length)) {
        for (i in 0 until minOf(window_length, chunk.length)) {
            if (chunk[i] == '?') continue

            if (window[i] == '?') window[i] = chunk[i]

            if (chunk[i] != window[i]) return false
        }
    }
    return true
}
private fun part1(grid: List<String>): Int {
    var sum = 0
    for (line in grid) {
        var shortest_len = line.length

        for (k in 1 until line.length) {
            if (possible(line, k)) {
                shortest_len = k
                break
            }
        }

        sum += shortest_len
    }

    return sum
}

private fun part2(line: String): Int {
    return part1(listOf(line))
}

fun main() {
    val testLines = readInput("inputs/day4.sample.txt")
    check(part1(testLines) == 16)
    val testLines1 = readInput("inputs/day4-1.sample.txt")
    check(part2(testLines1.first()) == 16)

    val lines = readInput("inputs/day4.txt")
    println("Part 1: ${part1(lines)}")
    println("Part 2: ${part2(lines.joinToString(""))}")
}
