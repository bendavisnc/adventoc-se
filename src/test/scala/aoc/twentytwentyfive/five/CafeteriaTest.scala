package aoc.twentytwentyfive.five

import aoc.twentytwentyfive.five.Cafeteria.*
import org.scalatest.funsuite.AnyFunSuite

class CafeteriaTest extends AnyFunSuite {

  test("input is parsed correctly") {
    assert((Seq((1, 3), (5, 7)), Seq(0, 2, 6)) == parseInput(s"""1-3
                                                                |5-7
                                                                |
                                                                |0
                                                                |2
                                                                |6""".stripMargin))
                                  
  }

  test("`freshIdCount`") {
    assert(3 == freshIdsCount(Seq((3,5), (10,14), (16,20), (12,18)), Seq(1, 5, 8, 11, 17, 32)))
  }

}
