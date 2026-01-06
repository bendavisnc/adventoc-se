package aoc.twentytwentyfive.four

import aoc.InputContextProvider
import aoc.*

import scala.annotation.tailrec

object PrintingDepartment extends InputContextProvider {

  type Grid = Seq[Seq[Char]]

  type Coord = (Int, Int)

  val PaperRoll = '@'

  val PaperRollAbsent = '.'

  val AdjacencyLimit = 3

  def parseInput(input: String): Grid = input.linesIterator.map(_.toCharArray.toSeq).toSeq

  def adjacencies(c: Coord, bounds: Coord): Seq[Coord] = {
    val deltas = Seq(-1, 0, 1)
    for {
      dx <- deltas
      dy <- deltas if !(dx == 0 && dy == 0)
      cx = c.x + dx
      cy = c.y + dy if cx >= 0 && cx < bounds.x && cy >= 0 && cy < bounds.y
    } yield (cx, cy)
  }

  def isOccupied(grid: Grid)(c: Coord): Boolean = grid(c.y)(c.x) == PaperRoll

  def size(grid: Grid): Coord =
    grid.headOption
      .flatMap(row => row.headOption.map(_ => (row.size, grid.size)))
      .getOrElse(throw new Exception("Bad grid."))

  type AdjacencyCounts = Map[Int, Map[Int, Int]]

  def incrementAdjacents(counts: AdjacencyCounts, coord: Coord, bounds: Coord): AdjacencyCounts =
    adjacencies(coord, bounds).foldLeft(counts) { (acc, c) =>
      acc.updatedWith(c.x) {
        case Some(codomain) =>
          Some(codomain.updated(c.y, codomain.get(c.y).orElse(Some(0)).map(_ + 1).get))
        case None => Some(Map.empty.updated(c.y, 1))
      }
    }

  def adjacencyCounts(grid: Grid): AdjacencyCounts = {
    val bounds = size(grid)
    val occupied: Seq[Coord] =
      Range(0, bounds.x).flatMap(x => Range(0, bounds.y).map(y => (x, y))).filter(isOccupied(grid))

    occupied.foldLeft[AdjacencyCounts](Map.empty) { (acc, c) =>
      incrementAdjacents(acc, c, bounds)
    }
  }

  def countsLessThanSummed(grid: Grid, counts: AdjacencyCounts, n: Int): Int = {
    val bounds = size(grid)
    val occupied: Seq[Coord] =
      Range(0, bounds.x).flatMap(x => Range(0, bounds.y).map(y => (x, y))).filter(isOccupied(grid))
    occupied.count(c => n >= counts.get(c.x).flatMap(xMap => xMap.get(c.y)).getOrElse(0))
  }

  def gridNext(grid: Grid, counts: AdjacencyCounts, n: Int): Grid =
    grid.zipWithIndex.map { (row, y) =>
      row.zipWithIndex.map { (c, x) =>
        if (!isOccupied(grid)(x, y))
          PaperRollAbsent
        else if (n >= counts.get(x).flatMap(xMap => xMap.get(y)).getOrElse(0))
          PaperRollAbsent
        else
          grid(y)(x)
      }
    }

  def countsLessThanContinuous(grid: Grid, n: Int): Int = {
    @tailrec
    def go(g: Grid, acc: Int, lastCount: Option[Int]): Int =
      if (lastCount.exists(_ < 1))
        acc + lastCount.get
      else {
        val counts  = adjacencyCounts(g)
        val count   = countsLessThanSummed(g, counts, n)
        val accNext = acc + lastCount.getOrElse(0)
        val gNext   = gridNext(g, counts, n)
        go(gNext, accNext, Option(count))
      }
    go(grid, 0, None)
  }

  def main(args: Array[String]): Unit =
    time {
      val isContinuousRemoval = args.headOption.exists(_.toBoolean)
      val grid                = parseInput(input())
      println {
        if (isContinuousRemoval)
          countsLessThanContinuous(grid, AdjacencyLimit)
        else {
          val counts = adjacencyCounts(grid)
          val sum    = countsLessThanSummed(grid, counts, AdjacencyLimit)
          sum
        }
      }
    }
}
