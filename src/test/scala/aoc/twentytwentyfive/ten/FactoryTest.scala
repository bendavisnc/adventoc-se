package aoc.twentytwentyfive.ten

import aoc.twentytwentyfive.ten.Factory.*
import cats.data.StateT
import org.scalatest.funsuite.AnyFunSuite

import scala.collection.immutable.HashSet
import org.scalatest.prop.TableDrivenPropertyChecks.*

class FactoryTest extends AnyFunSuite {

  val testMachines = Seq(
    "[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}",
    "[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}",
    "[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}",
    "[...#..] (2,3,4,5) (2,3) (0,1,3,4) (1,2,5) (5) (0,1) {23,42,42,29,15,33}",
    "[...#.#] (2,5) (0,1) (0,3,4) (3,5) (4) (1,4) (0,1,2,3) (0,1,2,5) {43,48,41,28,198,42}"
  )

  test("find least buttons lights solution") {
    val expectedResults = Seq(2, 3, 2, 5, 1)
    val testCases       =
      Table(heading = ("machine", "expected"), rows = testMachines.zip(expectedResults) *)

    forAll(testCases) { (machine, expected) =>
      {
        assert(leastButtonPressesLights(Machine(machine)) == expected)
      }
    }
  }

  test("find least buttons joltages solution") {
    val expectedResults = Seq(10, 12, 11, 70, 240)
    val testCases       =
      Table(heading = ("machine", "expected"), rows = testMachines.zip(expectedResults) *)

    forAll(testCases) { (machine, expected) =>
      {
        assert(leastButtonPressesJoltages(Machine(machine)) == expected)
      }
    }
  }

}
