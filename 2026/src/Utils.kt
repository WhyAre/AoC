import java.io.File

fun readInput(filename : String) : List<String> {
    return File(filename).readLines()
}
