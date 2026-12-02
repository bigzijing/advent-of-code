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
    .foldLeft((0, 'r')) {
      case ((acc, curr), next) =>
        val nextIn = map.getOrElse(next, 0)
        val currIn = map.getOrElse(curr, 0)

        val toMove = if nextIn > currIn then nextIn - currIn else len - (currIn - nextIn)

        (acc + toMove, next)
    }

  println(res)
