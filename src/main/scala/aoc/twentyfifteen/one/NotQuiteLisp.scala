package aoc.twentyfifteen.one

import aoc.*
import cats.data.StateT

object NotQuiteLisp extends InputContextProvider {

  def parenToStep(c: Char): Step =
    c match {
      case '(' => Step.Up
      case ')' => Step.Down
      case _ =>
        throw new Exception(s"Unexpected character to convert to step from parenthesis, `$c`.")
    }

  def floorStepsSimpleSum(steps: Seq[Step]) = steps.map(_.toInt).sum

  type Floor = Int
  type Index = Int
  type S     = (Floor, Index)

  type EitherIndexOrA[A] = Either[Index, A]
  type StepState         = StateT[EitherIndexOrA, S, Unit]

  def stepUpdate(step: Step): StepState =
    StateT {
      case (floor, idx) =>
        val nextFloor = floor + step.toInt
        val nextIdx   = idx + 1

        if (nextFloor == -1)
          Left(nextIdx)
        else
          Right(((nextFloor, nextIdx), ()))
    }

  def floorStepsBasementFind(steps: Seq[Step]): Int = {
    val program: StepState =
      steps.foldLeft(StateT.pure[EitherIndexOrA, S, Unit](())) { (acc, step) =>
        acc.flatMap(_ => stepUpdate(step))
      }
    program.run((0, 0)).swap.getOrElse(throw new Exception("No basement reached"))
  }

  def parseInput(input: String): Seq[Step] = input.map(parenToStep)

  def main(args: Array[String]): Unit =
    time {
      val isBasementFind = args.headOption.exists(_.toBoolean)
      println {
        if (isBasementFind)
          parseInput.andThen(floorStepsBasementFind)(input())
        else
          parseInput.andThen(floorStepsSimpleSum)(input())
      }
    }
}
