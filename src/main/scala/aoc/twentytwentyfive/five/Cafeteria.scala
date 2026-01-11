package aoc.twentytwentyfive.five

import aoc.*

object Cafeteria extends InputContextProvider {

  type Id = Long
  type Range = (Long, Long)

  def parseInput(input: String): (Seq[Range], Seq[Id]) =
    val (rangesStr, idsStr) = input match {
      case s"${ranges}\n\n${ids}" => (ranges, ids)
    }
    val ranges = rangesStr.split("\n").map {
      case s"${start}-${end}" => (start.toLong, end.toLong)
    }
    val ids = idsStr.split("\n").map(_.toLong)
    (ranges, ids)

  def isInRange(start: Long, end: Long)(i: Long): Boolean = {
     start <= i && end >= i
  }

  def freshIdsCount(ranges: Seq[Range], ids: Seq[Id]) = 
    val rangePredicates: Seq[Long => Boolean] = ranges.map(isInRange.tupled)
    val rangeUberPredicate: Long => Boolean = (i) => rangePredicates.foldRight(false)((p, acc) => {
      p(i) || acc
    })
    ids.filter(rangeUberPredicate).size

  def main(args: Array[String]): Unit =
    time {
      val (ranges, ids) = parseInput(input())
      println(freshIdsCount(ranges, ids))
    }
}
