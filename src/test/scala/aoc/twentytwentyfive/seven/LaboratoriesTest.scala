package aoc.twentytwentyfive.seven

import aoc.twentytwentyfive.seven.Laboratories.*
import org.scalatest.funsuite.AnyFunSuite

class LaboratoriesTest extends AnyFunSuite {

  test("beams are inserted correctly") {
    assert(
      List("...S...",
           "...|...",
           "..|^|..",
           "..|.|..",
           ".|^|^|.",
           ".|.|.|.",
           ".|.|.|.")
      == insertBeams(
        List("...S...",
             ".......",
             "...^...",
             ".......",
             "..^.^..",
             ".......",
             ".......")))
  }

  test("splinters are counted correctly") {
    assert(
      3
      == beamSplittersCount(
        List("...S...",
             "...|...",
             "..|^|..",
             "..|.|..",
             ".|^|^|.",
             ".|.|.|.",
             ".|.|.|.")))
  }

  test("splinter possibilities are counted correctly") {
    assert(
      Map(1 -> 1, 3 -> 2, 5 -> 1)
      == gridBranchingPerColumn(
        List("...S...",
             "...|...",
             "..|^|..",
             "..|.|..",
             ".|^|^|.",
             ".|.|.|.",
             ".|.|.|.")))
  }
}
