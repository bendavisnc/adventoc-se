package aoc.twentytwentyfive.six

import aoc.twentytwentyfive.six.TrashCompactor.*
import org.scalatest.funsuite.AnyFunSuite

class TrashCompactorTest extends AnyFunSuite {

  test("input is parsed correctly") {
    assert(
      List(List("1", "2", "3"),
           List("4", "5", "6"),
           List("7", "8", "9"),
           List("a", "b", "c")
      ) == parseInput(
        s"""1 2 3
           |4 5 6
           |7 8 9
           |a b c""".stripMargin
      )
    )
  }

  test("input is parsed correctly -- with whitespace kept") {
    assert(
      List(List("1", " ", "2", " ", "3"),
           List("4", " ", "5", " ", "6"),
           List("7", " ", "8", " ", "9"),
           List("a", " ", "b", " ", "c")
      ) == parseInputKeepWhiteSpace(
        s"""1 2 3
           |4 5 6
           |7 8 9
           |a b c""".stripMargin
      )
    )
  }

  test("grid row column switch") {
    assert(
      List(List("a", "c"), List("b", "d")) == gridRowsColumnsSwitch(
        List(List("a", "b"), List("c", "d"))
      )
    )
    assert(
      List(List("a", "d"), List("b", "e"), List("c", "f")) == gridRowsColumnsSwitch(
        List(List("a", "b", "c"), List("d", "e", "f"))
      )
    )
  }

  test("process math operations") {
    val processMathOps_ = processMathOps.compose(gridRowsColumnsSwitch).compose(parseInput)
    assert(List(33210, 490, 4243455, 401) == processMathOps_("""123 328  51 64 
                                                               | 45 64  387 23 
                                                               |  6 98  215 314
                                                               |*   +   *   +  """.stripMargin))
  }

  test("process math operations -- right to left") {
    val processMathOps_ =
      processMathOpsRightToLeft.compose(gridRowsColumnsSwitch).compose(parseInputKeepWhiteSpace)
    assert(List(8544, 625, 3253600, 1058) == processMathOps_("""123 328  51 64 
                                                               | 45 64  387 23 
                                                               |  6 98  215 314
                                                               |*   +   *   +  """.stripMargin))
  }

}
