package aoc.twentyfifteen.one

import aoc.InputContextProvider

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

  def floorStepsBasementFind(steps: Seq[Int]) = {
    @tailrec
    def go(s: Seq[Int], acc: Int, i: Int): Int =
      if (acc == -1) i else go(s.tail, acc + s.head, i + 1)
    go(steps, 0, 0)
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
