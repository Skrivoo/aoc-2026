//> using dep com.lihaoyi::os-lib:0.11.10

@main def day02(): Unit =

  def enumeratreDirectionLetter(letter: String, modifier: Int = 0): Int = 
    val correspondingNumber = letter match
      case "r" => 1
      case "o" => 2
      case "y" => 3
      case "g" => 4
      case "b" => 5
      case _ => 6
    Math.abs(correspondingNumber - modifier)

  def readInput(fileName: String): List[String] =
    val path = os.pwd / "inputs" / fileName
    os.read(path).split("").toList

  def countDistance(numbers: List[Int], acc: Int = 0, currentPosition: Int = 1): Int =
    numbers.headOption match
      case Some(number) => {
        val tookDistance = if (Math.abs(currentPosition - number) == 0) 6 else ( if (number < currentPosition) 6 - (currentPosition - number) else number - currentPosition)
        countDistance(numbers.tail, acc + tookDistance, number)
      }
      case None => acc
    
  val numbersTask1 = readInput("day02.txt").map(enumeratreDirectionLetter(_))
  val numbersTask2 = readInput("day02.txt").map(enumeratreDirectionLetter(_, 7)).sorted.reverse
  println(s"Task 1 res: ${countDistance(numbersTask1)}")
  println(s"Task 2 res: ${countDistance(numbersTask2, 1)}")
  