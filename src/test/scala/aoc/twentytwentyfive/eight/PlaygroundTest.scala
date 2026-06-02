package aoc.twentytwentyfive.eight

import aoc.twentytwentyfive.eight.Playground.*
import org.scalatest.funsuite.AnyFunSuite
import scala.collection.immutable.HashSet
import cats.data.StateT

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
          connectionLimit = Option(10)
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

  test("`connect` expanded") {
    val coords: Vector[Coord3D] = Vector(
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
    val coordCount  = coords.size
    val coordCombos = allCoordCombos(coordCount)
    val distances   = coordDistances(coords, coordCombos)

    val updateFn: Int => ConnectionState =
      i => StateT.modifyF(connectionUpdate.curried(coords)(distances)(None)(i))

    val program: ConnectionState =
      StateT
        .pure[EitherConnectResultOrA, Connections, Unit](())
        .flatMap(_ => updateFn(0))
        .flatMap(_ => updateFn(1))

    val Right((acc, _)) = program.run(Connections()): @unchecked
    assert(1 == acc.connectionGroups.size)

    val program2: ConnectionState =
      program
        .flatMap(_ => updateFn(2))

    // on the third pass, a new junction box connection set is added
    val Right((acc2, _)) = program2.run(Connections()): @unchecked
    assert(2 == acc2.connectionGroups.size)

  }
}
