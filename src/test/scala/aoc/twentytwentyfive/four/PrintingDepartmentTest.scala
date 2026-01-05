package aoc.twentytwentyfive.four

import aoc.twentytwentyfive.four.PrintingDepartment._
import org.scalatest.funsuite.AnyFunSuite

class PrintingDepartmentTest extends AnyFunSuite {

  test("adjacent coords are generated correctly") {
    assert(Seq((0, 1), (1, 0), (1, 1)) == adjacencies((0, 0), (10, 10)))
  }

  test("adjacencies are incremented correctly") {
    assert(
      Map(0 -> Map(1 -> 1), 1 -> Map(0 -> 1, 1 -> 1)) == incrementAdjacents(
        Map.empty,
        (0, 0),
        (10, 10)
      )
    )
  }

}
