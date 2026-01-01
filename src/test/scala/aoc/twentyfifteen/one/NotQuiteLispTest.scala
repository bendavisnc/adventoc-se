package aoc.twentyfifteen.one

import aoc.twentyfifteen.one.NotQuiteLisp.{
  floorStepsBasementFind,
  floorStepsSimpleSum,
  parenToNum
}
import org.scalatest.funsuite.AnyFunSuite

class NotQuiteLispTest extends AnyFunSuite {

  test("parens are parsed correctly") {
    assert(1 == parenToNum('('))
    assert(-1 == parenToNum(')'))
  }

  test("floor steps are applied correctly") {
    val floorsteps        = "(()(()(".map(parenToNum)
    val floorstepsApplied = floorStepsSimpleSum(floorsteps)
    assert(3 == floorstepsApplied)
  }

  test("floor steps can be used to find bottom floor, unless it's never reached") {
    val floorsteps = "(".map(parenToNum)
    assertThrows(floorStepsBasementFind(floorsteps))
  }

  test("floor steps can be used to find bottom floor") {
    val floorsteps        = "()())".map(parenToNum)
    val floorstepsApplied = floorStepsBasementFind(floorsteps)
    assert(5 == floorstepsApplied)
  }

}
