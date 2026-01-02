package aoc.twentyfifteen.one

import aoc.InputContextProvider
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

  sealed trait Stop
  case class Found(at: Int) extends Stop

  type StepState[A] = StateT[[X] =>> Either[Stop, X], S, A]

  def step(delta: Int): StepState[Unit] =
    StateT {
      case (floor, idx) =>
        val nextFloor = floor + delta
        val nextIdx   = idx + 1

        if (nextFloor == -1)
          Left(Found(nextIdx))
        else
          Right(((nextFloor, nextIdx), ()))
    }

  def floorStepsBasementFind(steps: Seq[Int]): Int = {
    val program: StepState[Unit] =
      steps.foldLeft(StateT.pure[[X] =>> Either[Stop, X], S, Unit](())) { (acc, delta) =>
        acc >> step(delta)
      }

    program.run((0, 0)) match {
      case Left(Found(i)) => i
      case Right(_) =>
        throw new Exception("No basement reached")
    }
  }

  def parseInput(input: String): Seq[Int] = input.map(parenToNum)

  def main(args: Array[String]): Unit = {
    val isBasementFind = args.headOption.exists(_.toBoolean)
    println {
      if (isBasementFind)
        parseInput.andThen(floorStepsBasementFind)(input())
      else
        parseInput.andThen(floorStepsSimpleSum)(input())
    }
  }

}
