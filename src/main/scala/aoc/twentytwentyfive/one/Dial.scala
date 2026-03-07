package aoc.twentytwentyfive.one

import Dial.DIAL_MAX

case class Dial(pointer: Int, hits: Int = 0, passes: Int = 0) {

  def rotate(step: DialStep): Dial = {
    val pointerNext     = Math.floorMod(pointer + step.amount, DIAL_MAX + 1)
    val hitsAcc         = hits + (if pointerNext == 0 then 1 else 0)
    val passesFull: Int = ((pointer + step.amount) / (DIAL_MAX + 1)).abs
    val passesLeftSide  = if pointer > 0 && (pointer + step.amount) <= 0 then 1 else 0
    val passesAcc       = passes + passesFull + passesLeftSide
    Dial(pointer = pointerNext, hits = hitsAcc, passes = passesAcc)
  }
}

object Dial {
  val DIAL_MAX = 99
}
