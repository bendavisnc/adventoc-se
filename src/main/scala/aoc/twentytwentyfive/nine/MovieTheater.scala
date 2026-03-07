package aoc.twentytwentyfive.nine

import aoc.InputContextProvider
import aoc.time

object MovieTheater extends InputContextProvider {

  type Coord = (Long, Long)

  type CoordIndexPair = (Int, Int)

  def parseInput(input: String): Vector[Coord] =
    input.linesIterator.toSeq.map { case s"${a},${b}" =>
      (a.toLong, b.toLong)
    }.toVector

  def allCoordCombos(n: Int): Seq[CoordIndexPair] =
    for {
      i <- Range(0, n)
      j <- Range(0, i)
    } yield (i, j)

  def area(a: Coord, b: Coord): Long =
    (a, b) match {
      case ((x1, y1), (x2, y2)) =>
        ((x2 - x1).abs + 1) * ((y2 - y1).abs + 1)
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

  def find(coords: Seq[Coord]): Any = {
    val maxX           = coords.map(_._1).max + 2
    val maxY           = coords.map(_._2).max + 2
    val coordsAndAreas = coordsByArea(coords = coords, coordCombos = allCoordCombos(coords.size))
    coordsAndAreas(0)
  }

  def main(args: Array[String]): Unit =
    time {
      println(find(coords = parseInput(input())))
    }

}
