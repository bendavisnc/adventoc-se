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

  val outsideTile = "⬜"

  case class FindResult(area: Long, coords: (Coord, Coord), grid: Option[String] = None)

  case class Compressed(coords: Seq[Coord], uncompress: Coord => Coord)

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
                   coordCombos: Seq[CoordIndexPair],
                   uncompress: Coord => Coord
  ): Seq[((Coord, Coord), Long)] =
    (for {
      (i, j) <- coordCombos
      ci @ (x1, y1) = coords(i)
      cj @ (x2, y2) = coords(j)
      if x1 != x2 && y1 != y2
      a = area(uncompress(ci), uncompress(cj))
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

  def outsideSet(width: Int, height: Int, isBoundary: Coord => Boolean): Set[Coord] =
    val directions = Seq((-1, 0), (1, 0), (0, -1), (0, 1))
    def loop(frontier: Seq[Coord], visited: Set[Coord], outside: Set[Coord]): Set[Coord] =
      frontier match {
        case (x, y) :: more => {
          if visited((x, y)) || x < 0 || y < 0 || x >= width || y >= height || isBoundary((x, y))
          then loop(more, visited, outside)
          else
            val extendedFrontier = more.concat(directions.map { case (dx, dy) =>
              (x + dx, y + dy)
            })
            loop(extendedFrontier, visited.+((x, y)), outside.+((x, y)))
        }
        case Nil => outside
      }
    val topLeft = (0, 0)
    assert(!isBoundary(topLeft), "Bad assumption, top left is included in boundary from input.")
    loop(Seq((0, 0)), Set.empty, Set.empty)

  def allCorners(coordA: Coord, coordB: Coord): Seq[Coord] =
    (coordA, coordB) match
      case ((x1, y1), (x2, y2)) =>
        val leftMostX = Seq(x1, x2).sorted.head
        val topMostY  = Seq(y1, y2).sorted.head
        val dx        = (x2 - x1).abs
        val dy        = (y2 - y1).abs
        Seq((leftMostX, topMostY),
            (leftMostX + dx, topMostY),
            (leftMostX + dx, topMostY + dy),
            (leftMostX, topMostY + dy)
        )

  def compressed(coords: Seq[Coord]): Compressed =
    val uniqueX                       = coords.map(_._1).toSet.toSeq.sorted
    val xToI: Map[Int, Int]           = uniqueX.zipWithIndex.map { case (x, i) => (x, i + 1) }.toMap
    val iToX: Map[Int, Int]           = xToI.map(_.swap)
    val uniqueY                       = coords.map(_._2).toSet.toSeq.sorted
    val yToI: Map[Int, Int]           = uniqueY.zipWithIndex.map { case (y, i) => (y, i + 1) }.toMap
    val iToY: Map[Int, Int]           = yToI.map(_.swap)
    def compress(coord: Coord): Coord = (xToI(coord._1), yToI(coord._2))
    def uncompress(coord: Coord): Coord = (iToX(coord._1), iToY(coord._2))
    Compressed(coords = coords.map(compress), uncompress = uncompress)

  def find(coords: Seq[Coord],
           compress: Boolean = false,
           respectBoundary: Boolean = false,
           skipGridPrint: Boolean = false
  ): FindResult = {
    val gridPadding      = 2
    val compressedCoords = if compress then compressed(coords) else null
    val coordinates      = if compress then compressedCoords.coords else coords
    val maxX: Int        = coordinates.map(_._1).max + gridPadding
    val maxY: Int        = coordinates.map(_._2).max + gridPadding
    val uncompress       = if compress then compressedCoords.uncompress else identity[Coord]
    val coordsAndAreas   = coordsByArea(coords = coordinates,
                                      coordCombos = allCoordCombos(coordinates.size),
                                      uncompress = uncompress
    )
    val isRedTile                = coordinates.toSet.contains
    val isRedOrGreenTile         = coordsToConnectedSet(coordinates)
    val isOutsideTile            = outsideSet(width = maxX, height = maxY, isRedOrGreenTile)
    val (coordsFound, areaFound) =
      if respectBoundary then
        coordsAndAreas
          .filter {
            case ((coordA, coordB), _) => {
              coordsToConnectedSet(coords = allCorners(coordA, coordB)).forall(coord =>
                !isOutsideTile(coord)
              )
            }
          }
          .headOption
          .getOrElse(
            throw new Exception("Couldn't find any rectangle with a perimeter inside of boundary.")
          )
      else coordsAndAreas(0)
    val isFoundTile = coordsFound.toList.toSet.contains
    val coordToTile = (coord: Coord) =>
      Seq((isFoundTile, foundTile),
          (isRedTile, redTile),
          (isRedOrGreenTile, greenTile),
          (isOutsideTile, outsideTile)
      )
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
      val compress =
        args.headOption.flatMap(arg => "--compress".r.findFirstMatchIn(arg)).isDefined

      val respectBoundary =
        args.headOption.flatMap(arg => "--respect-boundary".r.findFirstMatchIn(arg)).isDefined

      val skipGridPrint =
        args.headOption.flatMap(arg => "--skip-grid-print".r.findFirstMatchIn(arg)).isDefined

      val found =
        find(coords = parseInput(input()),
             compress = compress,
             respectBoundary = respectBoundary,
             skipGridPrint = skipGridPrint
        )
      if !skipGridPrint then println(found.grid.get)
      println(found.area)
    }

}
