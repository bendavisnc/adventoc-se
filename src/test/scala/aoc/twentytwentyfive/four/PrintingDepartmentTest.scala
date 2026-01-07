package aoc.twentytwentyfive.four

import aoc.twentytwentyfive.four.PrintingDepartment._
import org.scalatest.funsuite.AnyFunSuite

class PrintingDepartmentTest extends AnyFunSuite {

  test("adjacent coords are generated correctly") {
    assert(Seq((0, 1), (1, 0), (1, 1)) == adjacencies((0, 0), (10, 10)))
  }

  test("counts are added correctly") {
    val grid = parseInput("""..@@.@@@@.
                             |@@@.@.@.@@
                             |@@@@@.@.@@
                             |@.@@@@..@.
                             |@@.@@@@.@@
                             |.@@@@@@@.@
                             |.@.@.@.@@@
                             |@.@@@.@@@@
                             |.@@@@@@@@.
                             |@.@.@@@.@.""".stripMargin)

    val counts = adjacencyCounts(grid)
    assert(13 == countsLessThanSummed(grid, counts, AdjacencyLimit))
  }

}
