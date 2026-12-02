@main
def main(file: String = "input.txt") =
  val map = Map(
    'r' -> 1,
    'o' -> 2,
    'y' -> 3,
    'g' -> 4,
    'b' -> 5,
    'v' -> 6
  )

  val len = map.size

  val res = scala.io.Source.fromFile(file).getLines().toList.head
    .map(c => (c, map.getOrElse(c, 0)))
    .sortBy {
      case (_, count) => if count == 1 then Int.MinValue else -count
    }
    .foldLeft((0, ('r', 1))) {
      case ((acc, (curr, currIn)), (next, nextIn)) =>

        val toMove = if nextIn > currIn then nextIn - currIn else len - (currIn - nextIn)

        (acc + toMove, (next, nextIn))
    }

  println(res)
