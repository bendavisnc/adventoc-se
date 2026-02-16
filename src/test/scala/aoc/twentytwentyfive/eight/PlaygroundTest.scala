package aoc.twentytwentyfive.eight

import aoc.twentytwentyfive.eight.Playground.*
import org.scalatest.funsuite.AnyFunSuite
import scala.collection.immutable.HashSet

class PlaygroundTest extends AnyFunSuite {

  test("distance") {
    assert(14 == distance((6, 4, -3), (2, -8, 3)))
  }

  test("coord combos") {
    assert(Nil == allCoordCombos(1))
    assert(List((1, 0)) == allCoordCombos(2))
    assert(List((1, 0), (2, 0), (2, 1)) == allCoordCombos(3))
    assert(List((1, 0), (2, 0), (2, 1), (3, 0), (3, 1), (3, 2)) == allCoordCombos(4))
    def choose2N(n: Int): Int = (n * (n - 1)) / 2
    assert(choose2N(5) == allCoordCombos(5).size)
    assert(choose2N(10) == allCoordCombos(10).size)
    assert(choose2N(20) == allCoordCombos(20).size)
  }

  test("connect") {
    assert(
      Vector(HashSet(0, 7, 19, 14), HashSet(13, 17, 2, 18, 8), HashSet(12, 9), HashSet(11, 16))
        == connect(
          coords = Vector(
            (162, 817, 812),
            (57, 618, 57),
            (906, 360, 560),
            (592, 479, 940),
            (352, 342, 300),
            (466, 668, 158),
            (542, 29, 236),
            (431, 825, 988),
            (739, 650, 466),
            (52, 470, 668),
            (216, 146, 977),
            (819, 987, 18),
            (117, 168, 530),
            (805, 96, 715),
            (346, 949, 466),
            (970, 615, 88),
            (941, 993, 340),
            (862, 61, 35),
            (984, 92, 344),
            (425, 690, 689)
          ),
          connectionCount = Option(10)
        ).connections
    )
  }

  test("connect, all") {
    assert(
      ((117, 168, 530), (216, 146, 977))
        == connect(
          coords = Vector(
            (162, 817, 812),
            (57, 618, 57),
            (906, 360, 560),
            (592, 479, 940),
            (352, 342, 300),
            (466, 668, 158),
            (542, 29, 236),
            (431, 825, 988),
            (739, 650, 466),
            (52, 470, 668),
            (216, 146, 977),
            (819, 987, 18),
            (117, 168, 530),
            (805, 96, 715),
            (346, 949, 466),
            (970, 615, 88),
            (941, 993, 340),
            (862, 61, 35),
            (984, 92, 344),
            (425, 690, 689)
          )
        ).lastConnection
    )
  }

  test("hashsets") {
    val a = HashSet(1, 2, 3)
    val b = HashSet(3, 4, 5)
    assert(HashSet(1, 2, 3, 4, 5) == a.union(b))
  }
}
