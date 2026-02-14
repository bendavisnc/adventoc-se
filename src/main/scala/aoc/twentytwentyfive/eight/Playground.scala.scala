package aoc.twentytwentyfive.eight

import aoc.time
import aoc.InputContextProvider

object Playground extends InputContextProvider {

  type Coord = (Int, Int)
  type Coord3D = (Int, Int, Int)

  def parseInput(input: String): Seq[Coord3D] =
    input.linesIterator.toSeq.map { case s"${a},${b},${c}" =>
      (a.toInt, b.toInt, c.toInt)
    }

  def allCoordCombos(n: Int): Seq[Coord] =
    for {
      i <- Range(0, n)
      j <- Range(0, i)
    } yield (i, j)

  def distance(a: Coord3D, b: Coord3D): Double =
    (a, b) match {
      case ((x1, y1, z1), (x2, y2, z2)) => Math.pow(Math.pow(x1 - x2, 2) + Math.pow(y1 - y2, 2) + Math.pow(z1 - z2, 2), 0.5)
    }

  def main(args: Array[String]): Unit =
    time {
      val coords = parseInput(input())
      println(coords)
    }

}
