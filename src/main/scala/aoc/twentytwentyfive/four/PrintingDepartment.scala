package aoc.twentytwentyfive.four

import aoc.*
import scala.annotation.tailrec

object PrintingDepartment extends InputContextProvider {

  type Grid  = Vector[Vector[Char]]
  type Coord = (Int, Int)

  val PaperRoll       = '@'
  val PaperRollAbsent = '.'
  val AdjacencyLimit  = 3

  def parseInput(input: String): Grid =
    input.linesIterator.map(_.toVector).toVector

  def size(grid: Grid): Coord =
    grid.headOption match {
      case Some(row) => (row.size, grid.size)
      case None      => sys.error("Empty grid")
    }

  inline def inBounds(c: Coord, bounds: Coord): Boolean =
    c.x >= 0 && c.x < bounds.x &&
      c.y >= 0 && c.y < bounds.y

  inline def isOccupied(grid: Grid, c: Coord): Boolean =
    grid(c.y)(c.x) == PaperRoll

  def allCoords(bounds: Coord): IndexedSeq[Coord] =
    for {
      y <- 0 until bounds.y
      x <- 0 until bounds.x
    } yield (x, y)

  def adjacencies(c: Coord, bounds: Coord): IndexedSeq[Coord] =
    for {
      dx <- -1 to 1
      dy <- -1 to 1
      if !(dx == 0 && dy == 0)
      nx = c.x + dx
      ny = c.y + dy
      if inBounds((nx, ny), bounds)
    } yield (nx, ny)

  type AdjacencyCounts = Map[Coord, Int]

  def adjacencyCounts(grid: Grid): AdjacencyCounts = {
    val bounds = size(grid)

    val occupied =
      for {
        c <- allCoords(bounds)
        if isOccupied(grid, c)
      } yield c

    val adjacentCoords =
      for {
        c <- occupied
        n <- adjacencies(c, bounds)
      } yield n

    adjacentCoords.foldLeft(Map.empty[Coord, Int]) { (acc, c) =>
      acc.updated(c, acc.getOrElse(c, 0) + 1)
    }
  }

  def countsLessThanSummed(
    grid: Grid,
    counts: AdjacencyCounts,
    n: Int
  ): Int = {
    val bounds = size(grid)

    (for {
      c <- allCoords(bounds)
      if isOccupied(grid, c)
      if counts.getOrElse(c, 0) <= n
    } yield c).size
  }

  def gridNext(
    grid: Grid,
    counts: AdjacencyCounts,
    n: Int
  ): Grid =
    grid.zipWithIndex.map { (row, y) =>
      row.zipWithIndex.map { (cell, x) =>
        if (cell != PaperRoll) PaperRollAbsent
        else if (counts.getOrElse((x, y), 0) <= n) PaperRollAbsent
        else PaperRoll
      }
    }

  def countsLessThanContinuous(grid: Grid, n: Int): Int = {
    @tailrec
    def loop(g: Grid, acc: Int): Int = {
      val counts  = adjacencyCounts(g)
      val removed = countsLessThanSummed(g, counts, n)

      if (removed == 0)
        acc
      else
        loop(gridNext(g, counts, n), acc + removed)
    }

    loop(grid, 0)
  }

  def main(args: Array[String]): Unit =
    time {
      val continuous = args.headOption.exists(_.toBoolean)
      val grid       = parseInput(input())

      val result =
        if (continuous)
          countsLessThanContinuous(grid, AdjacencyLimit)
        else {
          val counts = adjacencyCounts(grid)
          countsLessThanSummed(grid, counts, AdjacencyLimit)
        }

      println(result)
    }
}
