@main
def main(file: String = "input.txt") = {

  val res = scala.io.Source.fromFile(file).getLines()
    .foldLeft(Map.empty[Int, Int]) {
      case (acc, next) =>
        val asInt = next.toInt
        val count = acc.getOrElse(asInt, 0)

        acc.updated(asInt, count + 1)
    }
    .toList
    .sortBy(-_._2)
    .take(3)
    .map(_._1)
    .foldLeft(1) {
      case (acc, next) => acc * next
    }

  println(res)
}