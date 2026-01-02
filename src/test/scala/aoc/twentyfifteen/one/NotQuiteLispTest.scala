package aoc.twentyfifteen.one

import aoc.twentyfifteen.one.NotQuiteLisp.{
  floorStepsBasementFind,
  floorStepsSimpleSum,
  parenToStep
}
import org.scalatest.funsuite.AnyFunSuite

class NotQuiteLispTest extends AnyFunSuite {

  test("parens are parsed correctly") {
    assert(1 == parenToStep('('))
    assert(-1 == parenToStep(')'))
  }

  test("floor steps are applied correctly") {
    val floorsteps        = "(()(()(".map(parenToStep)
    val floorstepsApplied = floorStepsSimpleSum(floorsteps)
    assert(3 == floorstepsApplied)
  }

  test("floor steps can be used to find bottom floor, unless it's never reached") {
    val floorsteps = "(".map(parenToStep)
    assertThrows(floorStepsBasementFind(floorsteps))
  }

  test("floor steps can be used to find bottom floor") {
    val floorsteps        = "()())".map(parenToStep)
    val floorstepsApplied = floorStepsBasementFind(floorsteps)
    assert(5 == floorstepsApplied)
  }

}
