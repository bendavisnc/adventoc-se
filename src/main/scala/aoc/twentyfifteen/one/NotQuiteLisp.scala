package aoc.twentyfifteen.one

import aoc.*
import cats.data.StateT
import cats.syntax.all.*

object NotQuiteLisp extends InputContextProvider {

  def parenToNum(c: Char): Int =
    c match {
      case '(' => 1
      case ')' => -1
      case _ =>
        throw new Exception(s"Unexpected character to convert to number from parenthesis, `$c`.")
    }

  def floorStepsSimpleSum(steps: Seq[Int]) = steps.sum

  type Floor = Int
  type Index = Int
  type S     = (Floor, Index)

  type EitherIndexOrA[A] = Either[Index, A]
  type StepState         = StateT[EitherIndexOrA, S, Unit]

  def step(delta: Int): StepState =
    StateT {
      case (-1, idx) => Left(idx)
      case (floor, idx) =>
        val nextFloor = floor + delta
        val nextIdx   = idx + 1
        Right(((nextFloor, nextIdx), ()))
    }

  def floorStepsBasementFind(steps: Seq[Int]): Int = {
    val program: StepState =
      steps.foldLeft(StateT.pure[EitherIndexOrA, S, Unit](())) { (acc, delta) =>
        acc.flatMap(_ => step(delta))
      }
    program.run((0, 0)).swap.getOrElse(throw new Exception("No basement reached"))
  }

  def parseInput(input: String): Seq[Int] = input.map(parenToNum)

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
