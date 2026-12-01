//> using dep com.lihaoyi::os-lib:0.11.10

@main def day01(): Unit =

  def readInput(fileName: String): List[String] =
    val path = os.pwd / "inputs" / fileName
    os.read.lines(path).toList

  val numbers = readInput("day01.txt").map(_.toInt)
  val ascendingWhateversByValue = numbers.foldLeft(Map[Int, Int]()) { (acc, num) =>
    acc.get(num) match
      case Some(value) => {
        acc ++ Map[Int, Int](num -> (value + 1))
      }
      case None => {
        acc ++ Map(num -> 1)
      }
  }.toSeq.sortBy(_._2)
  println(s"Task 1 res: ${ascendingWhateversByValue.reverse.take(3).map(_._1).product}")
  println(s"Task 2 res: ${ascendingWhateversByValue.take(3).map(_._1).product}")
  