package aoc.twentytwentyfive.one

import aoc.InputContextProvider

object SecretEntrance extends InputContextProvider {

  def parseInput(input: String): Seq[DialStep] = input.linesIterator.map(DialStep.apply).toSeq

  def applyDialSteps(steps: Seq[DialStep]) =
    steps.foldLeft(Dial(pointer = 50)) { case (dial, step) =>
      dial.rotate(step)
    }

  def main(args: Array[String]): Unit = {
    val isMethodClick    = args.headOption.exists(_.toBoolean)
    val dialStepsApplied = parseInput.andThen(applyDialSteps)(input())
    println {
      if isMethodClick then dialStepsApplied.passes else dialStepsApplied.hits
    }
  }

}
