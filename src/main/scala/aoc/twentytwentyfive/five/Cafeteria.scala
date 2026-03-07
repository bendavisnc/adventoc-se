package aoc.twentytwentyfive.five

import aoc.*

object Cafeteria extends InputContextProvider {

  type Id    = Long
  type Range = (Long, Long)

  def parseInput(input: String): (Seq[Range], Seq[Id]) =
    val (rangesStr, idsStr) = input match {
      case s"${ranges}\n\n${ids}" => (ranges, ids)
    }
    val ranges = rangesStr.split("\n").map { case s"${start}-${end}" =>
      (start.toLong, end.toLong)
    }
    val ids = idsStr.split("\n").map(_.toLong)
    (ranges, ids)

  def isInRange(start: Long, end: Long)(i: Long): Boolean = {
    start <= i && end >= i
  }

  def freshIdsCount(ranges: Seq[Range], ids: Seq[Id]) =
    val rangePredicates: Seq[Long => Boolean] = ranges.map(isInRange.tupled)
    val rangeUberPredicate: Long => Boolean   = i =>
      rangePredicates.foldRight(false)((p, acc) => {
        p(i) || acc
      })
    ids.filter(rangeUberPredicate).size

  def rangesNoIntersections(ranges: Seq[Range]): Seq[Range] =
    ranges
      .sortBy(_._1)
      .foldLeft(List.empty[Range]) {
        case ((priorStart, priorEnd) :: tail, (start, end)) if start <= priorEnd =>
          (priorStart, Math.max(end, priorEnd)) :: tail
        case (acc, e) => e :: acc
      }
      .reverse

  def freshIdsRangeSum(ranges: Seq[Range]): Long =
    rangesNoIntersections(ranges).flatMap { case (start, end) =>
      Seq(end - start, 1)
    }.sum

  def main(args: Array[String]): Unit =
    time {
      val allIds        = args.headOption.exists(_.toBoolean)
      val (ranges, ids) = parseInput(input())
      println(if allIds then freshIdsRangeSum(ranges) else freshIdsCount(ranges, ids))
    }
}
