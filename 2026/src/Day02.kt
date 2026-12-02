private fun charToInt(c : Char) : Int {
    return when (c) {
        'o' -> 1
        'y' -> 2
        'g' -> 3
        'b' -> 4
        'v' -> 5
        'r' -> 6
        else -> error("Unexpected char: $c")
    }

}

private fun part1(input: String) : Int {
    val numColours = 6
    var cur = 0
    var total = 0

    for (c in input) {
        val num = charToInt(c)
        var dist = (num - cur + numColours) % numColours

        if (dist == 0) dist = numColours

        cur = num
        total += dist
    }

    return total
}

private fun part2(input: String) : Int {
    val transformed = input.toList()
        .sortedByDescending { charToInt(it) }
        .joinToString("")
    return part1(transformed)
}

fun main() {
    check(part1("obbvb") == 16)
    check(part1("roygbv") == 11)
    check(part1("vbgyor") == 30)
    check(part1("vvvvvv") == 35)

    check(part2("rybryb") == 32)
    check(part2("vrvbvg") == 33)
    check(part2("groovyyoyo") == 55)
    check(part2("roygbvroygbvroygbv") == 103)


    val realInput = readInput("inputs/day2.txt")
    check(realInput.size == 1)
    println("Part 1: ${part1(realInput[0])}")
    println("Part 2: ${part2(realInput[0])}")
}
