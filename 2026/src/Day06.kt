private fun buildAdj(lines: List<String>): MutableMap<String, MutableList<String>> {
    val adj = mutableMapOf<String, MutableList<String>>()

    for (line in lines) {
        val (u, tmp) = line.split("-")
        val adjs = tmp.split(",")

        for (v in adjs) {
            adj.getOrPut(u) { mutableListOf() }.add(v)
            adj.getOrPut(v) { mutableListOf() }.add(u)
        }
    }

    return adj
}

private fun removeNode(adj: MutableMap<String, MutableList<String>>, u: String) {
    for (v in adj.getValue(u)) {
        adj.getValue(v).remove(u)
    }
    adj.remove(u)
}

private fun part1(lines: List<String>): String {
    val adj = buildAdj(lines)

    while (adj.size > 1) {
        println("$adj")
        println("${adj.size}")
        // Filter all nodes with degree < 4
        val nodesToDec = adj.filterValues { it.size < 4 }.keys
        println("${nodesToDec}")

        // Subtract from the set
        for (u in nodesToDec) {
            removeNode(adj, u)
        }
    }

    return adj.keys.single()
}

private typealias Point = Pair<Int, Int>

private val ORIENTATIONS = listOf<(Point) -> Point>(
    { (r, c) -> r to c },
    { (r, c) -> c to -r },
    { (r, c) -> -r to -c },
    { (r, c) -> -c to r },
    { (r, c) -> r to -c },
    { (r, c) -> -c to -r },
    { (r, c) -> -r to c },
    { (r, c) -> c to r },
)

// Lays the grid out in its own frame, with a corner at (0, 0).
private fun layout(adj: Map<String, List<String>>): Map<String, Point> {
    val corner = adj.entries.first { (_, v) -> v.size == 2 }.key
    val placed = mutableSetOf(corner)

    // Walk the top edge from the corner until the next corner.
    val top = mutableListOf(corner)
    var cur = adj.getValue(corner).first()
    while (true) {
        top.add(cur)
        placed.add(cur)
        if (adj.getValue(cur).size == 2) break
        cur = adj.getValue(cur).first { it !in placed && adj.getValue(it).size < 4 }
    }

    // Once a row is placed, each light's only unplaced neighbour is the one below it.
    val rows = mutableListOf<List<String>>(top)
    repeat(top.size - 1) {
        val row = rows.last().map { above -> adj.getValue(above).single { it !in placed } }
        placed.addAll(row)
        rows.add(row)
    }

    return rows
        .flatMapIndexed { r, row -> row.mapIndexed { c, id -> id to (r to c) } }
        .toMap()
}

private fun part2(lines: List<String>, anchors: Map<String, Point>, query: String): String {
    val pos = layout(buildAdj(lines))
    val (firstId, firstTarget) = anchors.entries.first()

    val place = ORIENTATIONS.firstNotNullOf { orient ->
        val (r0, c0) = orient(pos.getValue(firstId))
        val (dx, dy) = firstTarget.first - r0 to firstTarget.second - c0
        val candidate = { id: String ->
            orient(pos.getValue(id)).let { (r, c) -> r + dx to c + dy }
        }
        candidate.takeIf { anchors.all { (id, target) -> candidate(id) == target } }
    }

    val (x, y) = place(query)
    return "$x,$y"
}

private val SAMPLE_ANCHORS = mapOf("1" to (11 to 20), "2" to (10 to 22), "3" to (12 to 20))
private val ANCHORS = mapOf("1" to (47 to 30), "2" to (29 to 59), "3" to (56 to 35))

fun main() {
    val testLines = readInput("inputs/day6.sample.txt")
    check(part1(testLines) == "6")
    check(part2(testLines, SAMPLE_ANCHORS, "7") == "12,22")

    val lines = readInput("inputs/day6.txt")
    println("Part 1: ${part1(lines)}")
    println("Part 2: ${part2(lines, ANCHORS, "2026")}")
}
