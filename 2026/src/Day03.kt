private fun part1(grid : List<List<Char>>) : Int {
    var squareCount = 0

    for (r in 0..<grid.size) {
        for (c1 in 0..<grid[r].size) {
            if (grid[r][c1] != '#') continue

            for (c2 in c1 + 1..<grid[r].size) {
                if (grid[r][c2] != '#') continue

                // (r, c1) and (r, c2) are '#'
                // let side = c2 - c1
                // The other points are at (r + side, c1), and (r + side, c2)
                // println("Coords: ($r, $c1), ($r, $c2)")
                val side = c2 - c1
                if (r < grid.size - side && grid[r + side][c1] == '#' && grid[r + side][c2] == '#')
                    squareCount++
            }
        }
    }

    return squareCount
}

private fun part2(grid : List<List<Char>>) : Int {
    var squareCount = 0

    for (r1 in 0..<grid.size) {
        for (c1 in 0..<grid[r1].size) {
            if (grid[r1][c1] != '#') continue

            for (r2 in r1..<grid.size) {
                for (c2 in c1 + 1..<grid[r2].size) {
                    if (grid[r2][c2] != '#') continue

                    // (r1, c1) and (r2, c2) are '#'
                    // let dr = r2 - r1
                    // let dc = c2 - c1
                    // The other points are at (r1 + dc, c1 - dr), and (r2 + dc, c2 - dr)
                    // println("Coords: ($r1, $c1), ($r2, $c2)")
                    val dr = r2 - r1
                    val dc = c2 - c1

                    // If out of bounds
                    if (r1 + dc >= grid.size || r2 + dc >= grid.size) continue
                    if (c1 - dr < 0 || c2 - dr < 0) continue

                    if (grid[r1 + dc][c1 - dr] == '#' &&
                        grid[r2 + dc][c2 - dr] == '#')
                        squareCount++
                }
            }
        }
    }

    return squareCount
}

fun main() {
    val lines = readInput("inputs/day3.txt")
                    .map { it.toList() }
    println("Part 1: ${part1(lines)}")
    println("Part 2: ${part2(lines)}")
}
