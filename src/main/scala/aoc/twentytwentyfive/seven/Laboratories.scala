package aoc.twentytwentyfive.seven

import aoc.*
import pprint.pprintln

object Laboratories extends InputContextProvider {

  val Start: Char = 'S'
  val Beam: Char = '|'
  val Splinter: Char = '^'
  val Vacancy: Char = '.'

  type Grid = Seq[String]

  type Coord = (Int, Int)

  type BranchingCountsPerColumn = Map[Int, Long]

  def parseInput(input: String): Grid =
    input.linesIterator.toList

  def allCoords(bounds: Coord): IndexedSeq[Coord] =
    for {
      y <- 0 until bounds._2
      x <- 0 until bounds._1
    } yield (x, y)

  def beamInsertStep(grid: Grid, coord: Coord): Grid =
    val (x, y) = coord
    lazy val here = grid.lift(y).flatMap(_.lift(x))
    lazy val top = grid.lift(y - 1).flatMap(_.lift(x))
    lazy val left = grid.lift(y).flatMap(_.lift(x - 1))
    lazy val right = grid.lift(y).flatMap(_.lift(x + 1))
    val shouldInsert = (here, top, left, right) match {
      case (Some(Vacancy), Some(Start | Beam), _, _) => true
      case (_, _, Some(Splinter), _)                 => true
      case (_, _, _, Some(Splinter))                 => true
      case _                                         => false
    }
    if shouldInsert then {
      grid.updated(y, grid(y).updated(x, Beam))
    } else {
      grid
    }

  def beamSplittersCount(grid: Grid): Int =
    (for {
      i <- 1 until grid.size
      case (Beam, Splinter) <- grid(i - 1).zip(grid(i))
    } yield ()).size

  def insertBeams(grid: Grid): Grid =
    val bounds: Coord = (grid(0).size, grid.size)
    allCoords(bounds).foldLeft(grid)(beamInsertStep)

  def gridBranchingPerColumnStep(acc: BranchingCountsPerColumn, row: String): BranchingCountsPerColumn =
    if acc.isEmpty then {
      Map(row.indexOf(Start) -> 1)
    } else {
      acc.keys.foldLeft(Map.empty)((s: BranchingCountsPerColumn, i: Int) => {
        if row.charAt(i) == Splinter then {
          s.updatedWith(i - 1) {
            case None    => Some(acc(i))
            case Some(n) => Some(acc(i) + n)
          }.updatedWith(i + 1) {
            case None    => Some(acc(i))
            case Some(n) => Some(acc(i) + n)
          }
        } else {
          s.updatedWith(i) {
            case None    => Some(acc(i))
            case Some(n) => Some(acc(i) + n)
          }
        }
      })
    }

  def gridBranchingPerColumn(grid: Grid): BranchingCountsPerColumn =
    grid.foldLeft(Map.empty)(gridBranchingPerColumnStep)

  def main(args: Array[String]): Unit =
    time {
      val quantum = args.headOption.exists(_.toBoolean)
      val result = if quantum then {
        gridBranchingPerColumn(parseInput(input())).values.sum
      } else {
        beamSplittersCount(insertBeams(parseInput(input())))
      }
      println(result)
    }
}
