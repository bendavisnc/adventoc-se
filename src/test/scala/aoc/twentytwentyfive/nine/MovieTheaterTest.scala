package aoc.twentytwentyfive.nine

import aoc.twentytwentyfive.nine.MovieTheater.*
import cats.data.StateT
import org.scalatest.funsuite.AnyFunSuite

import scala.collection.immutable.HashSet

class MovieTheaterTest extends AnyFunSuite {

  val testCoords = Seq((7, 1), (11, 1), (11, 7), (9, 7), (9, 5), (2, 5), (2, 3), (7, 3))

  test("compressed coords") {
    assert(Seq((1, 1), (2, 1)) == compressed(Seq((2, 4), (3, 4))).coords)
    val Compressed(compressedCoords, uncompress) =
      compressed(testCoords)

    assert(Seq((2, 1), (4, 1), (4, 4), (3, 4), (3, 3), (1, 3), (1, 2), (2, 2)) == compressedCoords)
    assert((7, 1) == uncompress(2, 1))
    assert((7, 3) == uncompress(2, 2))

  }

  test("movie theater") {
    val findResult = find(coords = testCoords)
    assert("""⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜
             |⬜⬜⬜⬜⬜⬜⬜🟥🟩🟩🟩🟪⬜
             |⬜⬜⬜⬜⬜⬜⬜🟩⬛⬛⬛🟩⬜
             |⬜⬜🟥🟩🟩🟩🟩🟥⬛⬛⬛🟩⬜
             |⬜⬜🟩⬛⬛⬛⬛⬛⬛⬛⬛🟩⬜
             |⬜⬜🟪🟩🟩🟩🟩🟩🟩🟥⬛🟩⬜
             |⬜⬜⬜⬜⬜⬜⬜⬜⬜🟩⬛🟩⬜
             |⬜⬜⬜⬜⬜⬜⬜⬜⬜🟥🟩🟥⬜
             |⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜""".stripMargin == findResult.grid.get)
    assert(50 == findResult.area)

    val findResultRespectBoundary = find(coords = testCoords, respectBoundary = true)
    assert(
      """⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜
        |⬜⬜⬜⬜⬜⬜⬜🟥🟩🟩🟩🟥⬜
        |⬜⬜⬜⬜⬜⬜⬜🟩⬛⬛⬛🟩⬜
        |⬜⬜🟪🟩🟩🟩🟩🟥⬛⬛⬛🟩⬜
        |⬜⬜🟩⬛⬛⬛⬛⬛⬛⬛⬛🟩⬜
        |⬜⬜🟥🟩🟩🟩🟩🟩🟩🟪⬛🟩⬜
        |⬜⬜⬜⬜⬜⬜⬜⬜⬜🟩⬛🟩⬜
        |⬜⬜⬜⬜⬜⬜⬜⬜⬜🟥🟩🟥⬜
        |⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜⬜""".stripMargin == findResultRespectBoundary.grid.get
    )
    assert(24 == findResultRespectBoundary.area)

    val findResultRespectBoundaryCompress =
      find(coords = testCoords, respectBoundary = true, compress = true)
    assert(
      """⬜⬜⬜⬜⬜⬜
        |⬜⬜🟥🟩🟥⬜
        |⬜🟪🟥⬛🟩⬜
        |⬜🟥🟩🟪🟩⬜
        |⬜⬜⬜🟥🟥⬜
        |⬜⬜⬜⬜⬜⬜""".stripMargin == findResultRespectBoundaryCompress.grid.get
    )
    assert(24 == findResultRespectBoundaryCompress.area)

  }

}
