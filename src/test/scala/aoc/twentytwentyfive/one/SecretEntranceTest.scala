package aoc.twentytwentyfive.one

import aoc.twentytwentyfive.one.{ DialStep, SecretEntrance }
import org.scalatest.funsuite.AnyFunSuite

class SecretEntranceTest extends AnyFunSuite {

  test("dialsteps are parsed correctly") {
    assert(-1 == DialStep("L1").amount)
    assert(1 == DialStep("R1").amount)
    assert(102 == DialStep("R102").amount)
  }

  test("dialsteps are applied correctly") {
    val dialsteps =
      List("L68", "L30", "R48", "L5", "R60", "L55", "L1", "L99", "R14", "L82").map(DialStep.apply)
    val dial = SecretEntrance.applyDialSteps(dialsteps)
    assert(3 == dial.hits)
    assert(6 == dial.passes)
  }
}
