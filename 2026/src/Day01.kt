import java.io.File

private fun part1(input: List<Int>): Int {
    return input.groupingBy { it }.eachCount()
        .toList()
        .sortedByDescending { (_, count) -> count }
        .take(3)
        .fold(1) { acc, (id, _) -> acc * id }
}

private fun part2(input: List<Int>): Int {
    return input.groupingBy { it }.eachCount()
        .toList()
        .sortedBy { (_, count) -> count }
        .take(3)
        .fold(1) { acc, (id, _) -> acc * id }
}

fun main() {
    val testInput = File("inputs/day1.sample.txt").readLines().map { it.toInt() }
    check(part1(testInput) == 186276)
    check(part2(testInput) == 193050)

    val realInput = File("inputs/day1.txt").readLines().map { it.toInt() }
    println("Part 1: ${part1(realInput)}")
    println("Part 2: ${part2(realInput)}")
}
