package aoc.twentytwentyfive.five

import aoc.*

object Cafeteria extends InputContextProvider {

  type Id = Int
  type Range = (Int, Int)

  def parseInput(input: String): (Seq[Range], Seq[Id]) =
    val (rangesStr, idsStr) = input match {
      case s"${ranges}\n\n${ids}" => (ranges, ids)
    }
    val ranges = rangesStr.split("\n").map {
      case s"${start}-${end}" => (start.toInt, end.toInt)
    }
    val ids = idsStr.split("\n").map(_.toInt)
    (ranges, ids)

  def isInRange(start: Int, end: Int)(i: Int): Boolean = {
     start <= i && end >= i
  }

  def freshIdsCount(ranges: Seq[Range], ids: Seq[Id]) = 
    val rangePredicates: Seq[Int => Boolean] = ranges.map(isInRange.tupled)
    val rangeUberPredicate: Int => Boolean = (i) => rangePredicates.foldRight(false)((p, acc) => {
      p(i) || acc
    })
    ids.filter(rangeUberPredicate).size

  def main(args: Array[String]): Unit =
    time {
      val (ranges, ids) = parseInput(input())
      println(freshIdsCount(ranges, ids))
    }
}
