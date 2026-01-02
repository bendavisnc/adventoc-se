package aoc.twentyfifteen.one

import aoc.twentyfifteen.one.NotQuiteLisp.{
  floorStepsBasementFind,
  floorStepsSimpleSum,
  parenToStep,
  stepUpdate,
  EitherIndexOrA,
  S,
  StepState
}
import aoc.twentyfifteen.one.Step.{ Down, Up }
import cats.data.StateT
import org.scalatest.funsuite.AnyFunSuite

class NotQuiteLispTest extends AnyFunSuite {

  test("parens are parsed correctly") {
    assert(Up == parenToStep('('))
    assert(Down == parenToStep(')'))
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

  test("`floorStepsBasementFind` expanded") {
    val program: StepState =
      StateT
        .pure[EitherIndexOrA, S, Unit](())
        .flatMap(_ => stepUpdate(Up))
        .flatMap(_ => stepUpdate(Down))
        .flatMap(_ => stepUpdate(Up))
        .flatMap(_ => stepUpdate(Down))
        .flatMap(_ => stepUpdate(Down))

    val Right(result) = program.run((0, 0)).swap: @unchecked
    assert(5 == result)
  }
}
