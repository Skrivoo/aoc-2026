//> using dep com.lihaoyi::os-lib:0.11.10
import scala.util.Try

@main def day03(): Unit =

  sealed trait Field
  case class Ground(x: Int, y: Int) extends Field
  case class Tree(x: Int, y: Int) extends Field

  def readAndProcessInput(fileName: String): List[List[Field]] =
    val path = os.pwd / "inputs" / fileName
    val lines = os.read.lines(path).toList
    lines.zipWithIndex.map((line, x) => 
      line.zipWithIndex.map((field, y) => {
      field match
        case '#' => Tree(x, y)
        case _ => Ground(x, y)
    }).toList)
  val map = readAndProcessInput("day03.txt")

  def isItMakeASquare(coordinates: Tuple2[Int, Int], sideLength: Int): Boolean = 
    try
      val a: Field = map(coordinates._1 + sideLength)(coordinates._2)
      val b: Field = map(coordinates._1 + sideLength)(coordinates._2 + sideLength)
      (a, b) match
        case (Tree(_, _), Tree(_, _)) => true
        case _ => false
    catch
      case e: IndexOutOfBoundsException => false
      case _ => false

  def isItMakeARotatedSquare(tree: Tree, anotherTree: Tree, left: Int, down: Int): Boolean = 
     try
      val a: Field = map(tree.x + down)(tree.y - left)
      val b: Field = map(anotherTree.x + down)(anotherTree.y - left)
      (a, b) match
        case (Tree(_, _), Tree(_, _)) => true
        case _ => false
      catch
        case e: IndexOutOfBoundsException => false
        case _ => false

  def getDistancesOfOtherTrees(line: List[Field], originalTreePosition: Int): List[Int] =
    line.collect{case t: Tree => t}.filter(_.y > originalTreePosition).map(_.y - originalTreePosition)
  
  def everyTreeCoordinateUntilTheRightBottomCorner(x: Int, y: Int): List[Tree] = 
    map.takeRight((map.length - x) + 1).flatMap((line) => line.collect{case t: Tree => t}.filter((t) => t.x > x && t.y > y))

  def task(isTask2: Boolean = false) =
    map.map((line: List[Field]) => {
      line.map((field: Field) => {
      field match
        case Ground(_, _) => 0
        case tree: Tree => {
          val otherTreeDistancesInThisRow: List[Int] = getDistancesOfOtherTrees(line, tree.y)
          val simpleSquares = otherTreeDistancesInThisRow.map((distanceToOriginalTree: Int) => {
            if (isItMakeASquare((tree.x, tree.y), distanceToOriginalTree)) 1
            else 0
          }).sum
          if (!isTask2) simpleSquares
          else
            // idea is the same as in task 1, I don't want to register the found trees so I look for every possibility from +1 in x and +1 in y until the right bottom corner.
            val everyTreeCoordinateToRightAndBelow: List[Tree] = everyTreeCoordinateUntilTheRightBottomCorner(tree.x, tree.y)
            val rotatedSquares = everyTreeCoordinateToRightAndBelow.count((anotherTree: Tree) => {
              val left = anotherTree.x - tree.x
              val down = anotherTree.y - tree.y
              isItMakeARotatedSquare(tree, anotherTree, left, down)
            })
            simpleSquares + rotatedSquares
        }
    })
  })

  println(s"Task 1 res: ${task().flatMap(_.toList).sum}")
  println(s"Task 2 res: ${task(true).flatMap(_.toList).sum}")
  