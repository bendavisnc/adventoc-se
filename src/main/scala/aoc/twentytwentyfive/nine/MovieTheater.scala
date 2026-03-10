package aoc.twentytwentyfive.nine

import aoc.InputContextProvider
import aoc.time

object MovieTheater extends InputContextProvider {

  type Coord = (Int, Int)

  type CoordIndexPair = (Int, Int)

  type Grid = Vector[Vector[String]]

  type Tile = String

  val foundTile = "🟪"

  val redTile = "🟥"

  val greenTile = "🟩"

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

  def coordsToConnectedSet(coords: Seq[Coord]): Set[Coord] =
    val asToBs: Seq[(Coord, Coord)] =
      coords.toSeq.sliding(2).map(v => (v.head, v.last)).toSeq.appended((coords.last, coords.head))
    asToBs.foldLeft(Set.empty[Coord]) {
      case (acc, ((x1, y1), (x2, y2))) if x1 == x2 => {
        val List(startY, endY) = (y1, y2).toList.sorted
        acc.concat(Range(startY, endY + 1).map(y => (x1, y)))
      }
      case (acc, ((x1, y1), (x2, y2))) if y1 == y2 => {
        val List(startX, endX) = (x1, x2).toList.sorted
        acc.concat(Range(startX, endX + 1).map(x => (x, y1)))
      }
      case (_, (c1, c2)) => throw new Exception(s"bad state, `${(c1, c2)}`.")
    }

  def find(coords: Seq[Coord],
           respectBoundary: Boolean = false,
           skipGridPrint: Boolean = false
  ): FindResult = {
    val gridPadding    = 2
    val maxX: Int      = coords.map(_._1).max + gridPadding
    val maxY: Int      = coords.map(_._2).max + gridPadding
    val coordsAndAreas = coordsByArea(coords = coords, coordCombos = allCoordCombos(coords.size))
    val (coordsFound, areaFound) = coordsAndAreas(0)
    val isRedTile                = coords.toSet.contains
    val isRedOrGreenTile         = coordsToConnectedSet(coords)
    val isFoundTile              = coordsFound.toList.toSet.contains
    val coordToTile              = (coord: Coord) =>
      Seq((isFoundTile, foundTile), (isRedTile, redTile), (isRedOrGreenTile, greenTile))
        .collectFirst {
          case (isSaidTile, saidTile) if isSaidTile(coord) => saidTile
        }
        .getOrElse(voidTile)
    val grid =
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
      val skipGridPrint =
        args.headOption.flatMap(arg => "--skip-grid-print".r.findFirstMatchIn(arg)).isDefined

      val compress =
        args.headOption.flatMap(arg => "--compress".r.findFirstMatchIn(arg)).isDefined

      val respectBoundary =
        args.headOption.flatMap(arg => "--respect-boundary".r.findFirstMatchIn(arg)).isDefined

      val found =
        find(coords = parseInput(input()),
             respectBoundary = respectBoundary,
             skipGridPrint = skipGridPrint
        )
      if !skipGridPrint then println(found.grid.get)
      println(found.area)
    }

}
