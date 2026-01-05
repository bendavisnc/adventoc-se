package aoc.twentytwentyfive.four

import aoc.InputContextProvider
import aoc.*

object PrintingDepartment extends InputContextProvider {

  type Grid = Seq[Seq[Char]]

  type Coord = (Int, Int)

  val PaperRoll = '@'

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

  def main(args: Array[String]): Unit =
    time {
      println {
        val grid   = parseInput(input())
        val counts = adjacencyCounts(grid)
        val sum    = countsLessThanSummed(grid, counts, AdjacencyLimit)
        sum
      }
    }
}
