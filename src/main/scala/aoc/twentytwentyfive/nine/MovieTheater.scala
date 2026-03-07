package aoc.twentytwentyfive.nine

import aoc.InputContextProvider
import aoc.time

object MovieTheater extends InputContextProvider {

  type Coord = (Int, Int)

  type CoordIndexPair = (Int, Int)

  type Grid = Vector[Vector[String]]

  type Tile = String

  val redTile = "🟥"

  val voidTile = "⬛"

  case class FindResult(area: Long, coords: (Coord, Coord), grid: Option[String] = None)

  def parseInput(input: String): Vector[Coord] =
    input.linesIterator.toSeq.map { case s"${a},${b}" =>
      (a.toInt, b.toInt)
    }.toVector

  def allCoordCombos(n: Int): Seq[CoordIndexPair] =
    for {
      i <- Range(0, n)
      j <- Range(0, i)
    } yield (i, j)

  def area(a: Coord, b: Coord): Long =
    (a, b) match {
      case ((x1, y1), (x2, y2)) =>
        ((x2.toLong - x1).abs + 1) * ((y2 - y1).abs + 1)
    }

  def coordsByArea(coords: Seq[Coord],
                   coordCombos: Seq[CoordIndexPair]
  ): Seq[((Coord, Coord), Long)] =
    (for {
      (i, j) <- coordCombos
      ci @ (x1, y1) = coords(i)
      cj @ (x2, y2) = coords(j)
      if x1 != x2 && y1 != y2
      a = area(ci, cj)
    } yield ((ci, cj), a)).sortBy(_._2)(Ordering.Long.reverse)

  def emptyGrid(width: Int, height: Int): Grid =
    for {
      _ <- Range(0, height).toVector
      row = Vector.fill(width)("")
    } yield row

  def gridWithTiles(grid: Grid, coordToTile: Coord => Tile): Grid =
    (for {
      y <- grid.indices
      x <- grid.head.indices
    } yield (x, y)).foldLeft(grid) { case (grid, coord @ (x, y)) =>
      grid.updated(y, grid(y).updated(x, coordToTile(coord)))
    }

  def gridToString(grid: Grid): String =
    String.join("\n", grid.map(row => String.join("", row *)) *)

  def find(coords: Seq[Coord],
           respectBoundary: Boolean = false,
           skipGridPrint: Boolean = false
  ): FindResult = {
    val maxX: Int      = coords.map(_._1).max + 2
    val maxY: Int      = coords.map(_._2).max + 2
    val coordsAndAreas = coordsByArea(coords = coords, coordCombos = allCoordCombos(coords.size))
    val (coordsFound, areaFound) = coordsAndAreas(0)
    val isRedTile                = coords.toSet.contains
    val coordToTile              = (c: Coord) => if isRedTile(c) then redTile else voidTile
    val grid                     =
      if skipGridPrint then None
      else
        Option(
          gridToString(
            gridWithTiles(grid = emptyGrid(width = maxX, height = maxY), coordToTile = coordToTile)
          )
        )
    FindResult(area = areaFound, coords = coordsFound, grid = grid)
  }

  def main(args: Array[String]): Unit =
    time {
      val skipGridPrint = args.headOption match
        case Some("--skip-grid-print") => true
        case _                         => false

      val found =
        find(coords = parseInput(input()), respectBoundary = false, skipGridPrint = skipGridPrint)
      if !skipGridPrint then println(found.grid.get)
      println(found.area)
    }

}
