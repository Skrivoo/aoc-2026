//> using dep com.lihaoyi::os-lib:0.11.10
import scala.util.Try

@main def day05(): Unit =

  sealed trait Instruction
  case object Octal extends Instruction
  case object Backspace extends Instruction
  case class Divider(value: Int) extends Instruction
  case class Multiplier(value: Int) extends Instruction
  case class AppendingValue(value: Int) extends Instruction
  case class Replacer(from: Int, to: Int) extends Instruction

  def readAndProcessInput(fileName: String): List[Instruction] =
    val path = os.pwd / "inputs" / fileName
    val stringInstructions = os.read(path).split(" ").toList
    stringInstructions.map((instruction) =>
      instruction match
        case s"[$number]" if number.forall(_.isDigit) => AppendingValue(number.toInt)
        case s"[*$number]" => Multiplier(number.toInt)
        case s"[/$number]" => Divider(number.toInt)
        case s"[$from->$to]" => Replacer(from.toInt, to.toInt)
        case s"[oct]" => Octal
        case _ => Backspace
    )

  def limitToFourDigits(input: Int, original: Int): Int =
    if (input > 9999) original
    else input

  def solve(instructionList: List[Instruction], displayValue: Int = 0): Int =
      instructionList.headOption match
        case Some(AppendingValue(value)) => 
          if (displayValue == 0) solve(instructionList.tail, value)
          else solve(instructionList.tail, limitToFourDigits(s"${displayValue}${value}".toInt, displayValue))
        case Some(Multiplier(value)) => solve(instructionList.tail, limitToFourDigits(value * displayValue, displayValue))
        case Some(Divider(value)) =>
          if (displayValue == 0) solve(instructionList.tail, displayValue)
          else solve(instructionList.tail, displayValue / value)
        case Some(Replacer(from, to)) => solve(instructionList.tail, displayValue.toString().replaceAllLiterally(from.toString(), to.toString()).toInt)
        case Some(Backspace) =>
          if (displayValue < 10) solve(instructionList.tail, 0)
          else solve(instructionList.tail, displayValue.toString().substring(0, displayValue.toString().length() - 1).toInt)
        case Some(Octal) => solve(instructionList.tail, limitToFourDigits(displayValue.toOctalString.toInt, displayValue))
        case None => displayValue

  def solver(instructions: Set[List[Instruction]], accSet: Set[Int] = Set.empty): Set[Int] =    
    instructions.headOption match
      case Some(instructionList) =>
        solver(instructions.tail, accSet + solve(instructionList))
      case None => accSet
  
  val instructions = readAndProcessInput("day05.txt")
  val startInstructions = instructions.filter(_.isInstanceOf[AppendingValue | Replacer])
  val res = startInstructions.map((startInstruction) => {
    val duplicatedInstructions = instructions ++ instructions
    val permutationsWithFirstTwoElementsOrderOne = duplicatedInstructions.combinations(2).toSet
    val permutationsWithTwoElements = permutationsWithFirstTwoElementsOrderOne ++ permutationsWithFirstTwoElementsOrderOne.map(_.reverse)
    val threeElementOptions = permutationsWithTwoElements.map(List(startInstruction) ++ _)
    val twoElementOptions = instructions.map(List(startInstruction) ++ List(_)).toSet
    solver(threeElementOptions ++ twoElementOptions ++ Set(List(startInstruction)))
  })

  def solveTask2(numberSet: Set[Int]): Set[Int] =
    val extendedSet = instructions.flatMap((instruction) =>
      if (numberSet.size != 0) numberSet.map((number) => solve(List(instruction), number))
      else Set(solve(List(instruction)))
    ).toSet ++ numberSet
    if (numberSet.size == extendedSet.size) numberSet
    else solveTask2(extendedSet)
    
  println(s"Task 1 res: ${res.flatten.toSet.sum}")
  println(s"Task 2 res: ${solveTask2(Set.empty).sum}")
  