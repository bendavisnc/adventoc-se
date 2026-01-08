package aoc.twentytwentyfive.two

import aoc.twentytwentyfive.two.GiftShop.*
import org.scalatest.funsuite.AnyFunSuite

class GiftShopTest extends AnyFunSuite {

  test("input is parsed as expected") {
    assert(Seq("0", "1", "2", "10", "11", "12") == parseInput("0-2,10-12"))
  }

  test("`isValid` behaves correctly") {
    assert(!isValid("55"))
    assert(!isValid("6464"))
    assert(isValid("64641"))
  }

  test("`multiples` returns correct values") {
    assert(Seq(1, 2) == multiples(4))
    assert(Seq(1, 2, 5) == multiples(10))
  }

  test("`isValidLoosedEdition` behaves correctly") {
    assert(!isValidLoosenedEdition("38593859"))
    assert(!isValidLoosenedEdition("2121212121"))
  }
}
