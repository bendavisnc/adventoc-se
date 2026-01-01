package aoc.twentyfifteen.one

import aoc.InputContextProvider
import cats.Applicative.ops.toAllApplicativeOps
import cats.Traverse
import cats.data.State

import scala.annotation.tailrec

object NotQuiteLisp extends InputContextProvider {

  def parenToNum(c: Char): Int =
    c match {
      case '(' => 1
      case ')' => -1
      case _ =>
        throw new Exception(s"Unexpected character to convert to number from parenthesis, `$c`.")
    }

  def floorStepsSimpleSum(steps: Seq[Int]) = steps.sum

//  def floorStepsBasementFind(steps: Seq[Int]) = {
//    @tailrec
//    def go(s: Seq[Int], acc: Int, i: Int): Int =
//      if (acc == -1) i else go(s.tail, acc + s.head, i + 1)
//    go(steps, 0, 0)
//  }

  type S = (Int, Int, Option[Int]) // (floor, index, foundAt)

  def step(delta: Int): State[S, Unit] =
    State.modify {
      case (floor, idx, found) =>
        val nextFloor = floor + delta
        val nextIdx   = idx + 1
        val found2 =
          if (nextFloor == -1 && found.isEmpty) Some(nextIdx) else found
        (nextFloor, nextIdx, found2)
    }

  def floorStepsBasementFind(steps: Seq[Int]): Int = {
    val program: State[S, Unit] = Traverse[Seq].traverse(steps)(step).void
    val initial                 = (0, 0, None)
    val finalState              = program.runS(initial).value
    finalState match {
      case (_, _, Some(foundIndex)) => foundIndex
      case _                        => throw new Exception("No basement reached.")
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
