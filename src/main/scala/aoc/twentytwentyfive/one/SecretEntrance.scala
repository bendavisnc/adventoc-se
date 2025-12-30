package aoc.twentytwentyfive.one

object SecretEntrance {

  def parseInput(input: String): Seq[DialStep] = input
    .linesIterator.map(DialStep.apply).toSeq

  def applyDialSteps(steps: Seq[DialStep]) = steps.foldLeft(Dial(pointer = 50)) {
    case (dial, step) => dial.rotate(step)
  }

  @main def run(includesPasses: Boolean = false): Unit = {
    val input: String = io.Source.fromResource("aoc/twentytwentyfive/one/input.txt").mkString
    val dialStepsApplied = parseInput.andThen(applyDialSteps)(input)
    println {
      if (includesPasses) dialStepsApplied.passes else dialStepsApplied.hits
    }
  }

}
