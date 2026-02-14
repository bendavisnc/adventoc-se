package aoc.twentytwentyfive.eight

import aoc.twentytwentyfive.eight.Playground.*
import org.scalatest.funsuite.AnyFunSuite

class PlaygroundTest extends AnyFunSuite {

  test("distance") {
    assert(14 == distance((6, 4, -3), (2, -8, 3)))
  }

  test("coord combos") {
    assert(Nil == allCoordCombos(1))
    assert(List((1, 0)) == allCoordCombos(2))
    assert(List((1, 0), (2, 0), (2, 1)) == allCoordCombos(3))
    assert(List((1, 0), (2, 0), (2, 1), (3, 0), (3, 1), (3, 2)) == allCoordCombos(4))
    def choose2N (n: Int): Int = (n * (n - 1)) / 2
    assert(choose2N(5) == allCoordCombos(5).size)
    assert(choose2N(10) == allCoordCombos(10).size)
    assert(choose2N(20) == allCoordCombos(20).size)
  }
}
