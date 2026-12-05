import java.math.BigInteger

private fun transform(num: BigInteger, op: String) : BigInteger {
    return when {
        op.startsWith("*") -> num * op.drop(1).toBigInteger()
        op.startsWith("/") -> num / op.drop(1).toBigInteger()
        "->" in op -> {
            val (a, b) = op.split("->")
            num.toString().replace(a, b).toBigInteger()
        }
        op == "oct" -> num.toString(8).toBigInteger()
        op == "bksp" -> num / BigInteger.TEN
        else -> "$num$op".toBigInteger()
    }
}

private fun part1(line: String): BigInteger {
    var sum = BigInteger.ZERO

    val ops = line.split(" ").map { it.removeSurrounding("[", "]") }

    val visited = mutableSetOf(BigInteger.ZERO)
    val queue = ArrayDeque<Pair<BigInteger, Int>>()
    queue.add(BigInteger.ZERO to 0)
    while (queue.isNotEmpty()) {
        val (v, d) = queue.removeFirst()

        sum += v

        for (op in ops) {
            val next = transform(v, op)

            if (d + 1 > 3) continue

            if (!visited.add(next)) continue

            queue.add(next to d + 1)
        }
    }

    return sum
}

private fun part2(line: String): BigInteger {
    var sum = BigInteger.ZERO

    val ops = line.split(" ").map { it.removeSurrounding("[", "]") }

    val visited = mutableSetOf(BigInteger.ZERO)
    val queue = ArrayDeque<Pair<BigInteger, Int>>()
    queue.add(BigInteger.ZERO to 0)
    while (queue.isNotEmpty()) {
        val (v, d) = queue.removeFirst()

        sum += v

        for (op in ops) {
            val next = transform(v, op)

            if (next > 9999.toBigInteger()) continue

            if (!visited.add(next)) continue

            queue.add(next to d + 1)
        }
    }

    return sum
}
fun main() {
    val testLines = readInput("inputs/day5.sample.txt")
    check(part1(testLines.first()) == 4268.toBigInteger())
    check(part2(testLines.first()) == 35332647.toBigInteger())

    val lines = readInput("inputs/day5.txt")
    println("Part 1: ${part1(lines.first())}")
    println("Part 2: ${part2(lines.first())}")
}
