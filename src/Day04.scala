//> using dep com.lihaoyi::os-lib:0.11.10

@main def day04(): Unit =

  sealed trait Color
  case object Red extends Color
  case object Orange extends Color
  case object Yellow extends Color
  case object Green extends Color
  case object Blue extends Color
  case object Violet extends Color
  case object Unknown extends Color

  def generateEveryPossibleBarcode(barcodeColors: List[Color]): List[List[Color]] = 
    def rec(colors: List[Color]): List[List[Color]] =
      colors.indexWhere(_ == Unknown) match
        case -1 => List(colors)
        case index =>
          List(Red, Orange, Yellow, Green, Blue, Violet)
            .flatMap(color => rec(colors.updated(index, color)))
    rec(barcodeColors)

  def solveBarcode(colors: List[Color]): Int =
    def solve(leftList: List[Color], rightList: List[Color]): Int =
      rightList.headOption match
        case Some(color) => {
          val extendedLeftList = leftList ++ List(color)
          val decreasedRightList = rightList.tail
          val isThereAnyUnmatchingColor = decreasedRightList.zipWithIndex.exists((color, index) => 
            color != extendedLeftList(index % extendedLeftList.length)
          )
          if (isThereAnyUnmatchingColor == false) extendedLeftList.size
          else solve(extendedLeftList, decreasedRightList)
        }
        case None => leftList.size
    solve(List.empty, colors)

  def readAndProcessInput(fileName: String): List[List[Color]] =
    val path = os.pwd / "inputs" / fileName
    val lines = os.read.lines(path).toList
    lines.map((line) => {
        line.map(
          _ match
            case 'r' => Red 
            case 'o' => Orange
            case 'y' => Yellow
            case 'g' => Green 
            case 'b' => Blue 
            case 'v' => Violet 
            case _: Char => Unknown
        ).toList
      }
    )

  val barcodes = readAndProcessInput("day04.txt")
  val result = barcodes.map((barcodeColors) => {
    if (barcodeColors.toSet.size == 1 ||
       (barcodeColors.toSet.size == 2 && barcodeColors.contains(Unknown))
    ) 1
    else if (barcodeColors.contains(Unknown)) generateEveryPossibleBarcode(barcodeColors).map(solveBarcode).min
    else solveBarcode(barcodeColors)
    }
  )

  println(s"Task 1 res: ${result.sum}")

  // task 1 was done recursively but maybe it is a bit overkill for this task - also task2 is dying immediately with stack overflow :)
  def readAndProcessInput2(fileName: String): String =
    val path = os.pwd / "inputs" / fileName
    os.read.lines(path).toList.mkString("")
  val oneBigBarcode = readAndProcessInput2("day04.txt")
  def betterSolveBarcode(barcode: String, chunkSize: Int = 1): Int =
    if (chunkSize > barcode.length() / 2) barcode.length()
    val barcodePieces =  barcode.grouped(chunkSize).toList
    val anyDifferences = 0.to(chunkSize).exists((i) => {
      barcodePieces.map(_.lift(i).getOrElse('?')).toSet.-('?').size > 1
    })
    if (anyDifferences) betterSolveBarcode(barcode, chunkSize + 1)
    else chunkSize

  println(s"Task 2 res: ${betterSolveBarcode(oneBigBarcode)}")