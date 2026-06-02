package aoc.twentytwentyfive.ten

import aoc.InputContextProvider
import aoc.time
import cats.syntax.all.*
import Machine.*
import pprint.pprintln

// taken and adapted from -
// https://www.reddit.com/r/adventofcode/comments/1pk87hl/comment/ntp4njq/

object Factory extends InputContextProvider {

  def parseInput(input: String): Seq[Machine] = {
    input.linesIterator.toSeq.map(Machine.apply)
  }

  def selections[A](n: Int, xs: List[A]): List[List[A]] =
    List.fill(n)(xs).sequence

  def machineToIncrementsByJoltageIndexSeq(machine: Machine): Seq[Seq[Int]] =
    machine.buttons.map(button => {
      Range(0, machine.joltagesDiagram.size).map(i => {
        if button.contains(i) then 1 else 0
      })
    })

  def costsByParity(increments: Seq[Seq[Int]]): Map[Seq[Int], Map[Seq[Int], Int]] =
    val buttonsCount  = increments.size
    val joltagesCount = increments.head.size
    val allParities   = selections(joltagesCount, List(0, 1))
    val incrementsParityToIncrementsToCost: Map[Seq[Int], Map[Seq[Int], Int]] =
      allParities.zip(LazyList.continually(Map.empty[Seq[Int], Int])).toMap
    Range(0, buttonsCount + 1).foldLeft(incrementsParityToIncrementsToCost)(
      (acc, buttonsPressedCount) => {
        Range(0, buttonsCount)
          .combinations(buttonsPressedCount)
          .foldLeft(acc)((acc2, buttonIndexes) => {
            val incrementsAcc =
              buttonIndexes.foldLeft(List.fill(joltagesCount)(0))((acc3, buttonIndex) => {
                acc3.zip(increments(buttonIndex)).map((a, b) => a + b)
              })
            val incrementsAccParityMatch = incrementsAcc.map(_ % 2)
            acc2.updatedWith(incrementsAccParityMatch) {
              case Some(acc4) =>
                Some(acc4.updatedWith(incrementsAcc) {
                  case existingCost @ Some(_) => existingCost
                  case None                   => Some(buttonsPressedCount)

                })
              case None => throw new IllegalStateException()
            }
          })
      }
    )

  def leastButtonPressesLights(machine: Machine): Long =
    val costs          = costsByParity(machineToIncrementsByJoltageIndexSeq(machine))
    val parityByLights = machine.lightsDiagram.map {
      case false => 0
      case true  => 1
    }
    costs(parityByLights).values.min

  def leastButtonPressesJoltages(costs: Map[Seq[Int], Map[Seq[Int], Int]],
                                 joltagesTarget: Joltages
  ): Float =
    if Set(0) == joltagesTarget.toSet
    then 0
    else {
      val joltagesParityTarget = joltagesTarget.map(_ % 2)
      val costsAtJoltageParity = costs(joltagesParityTarget).filter((incs, _) => {
        incs.zip(joltagesTarget).forall(_ <= _)
      })
      if costsAtJoltageParity.isEmpty
      then Float.PositiveInfinity
      else
        costsAtJoltageParity
          .map((incs, cost) => {
            val joltagesTarget2 = joltagesTarget.zip(incs).map((a, b) => (a - b) / 2)
            cost + 2 * leastButtonPressesJoltages(costs, joltagesTarget2)
          })
          .min
    }

  def leastButtonPressesJoltages(increments: Seq[Seq[Int]], joltagesDiagram: Joltages): Long =
    val costs = costsByParity(increments)
    leastButtonPressesJoltages(costs, joltagesDiagram).toLong

  def leastButtonPressesJoltages(machine: Machine): Long = leastButtonPressesJoltages(
    machineToIncrementsByJoltageIndexSeq(machine),
    machine.joltagesDiagram
  )

  def factory(machines: Seq[Machine], joltages: Boolean = false): Long =
    val leastButtonPresses: Machine => Long =
      if joltages then leastButtonPressesJoltages else leastButtonPressesLights
    machines
      .map(leastButtonPresses)
      .sum

  def main(args: Array[String]): Unit =
    time {
      println {
        val joltages = args.headOption.contains("--joltages")
        factory(parseInput(input()), joltages = joltages)
      }
    }

}
