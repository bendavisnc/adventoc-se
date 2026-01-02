package aoc.gallivanting.vendingmachine

import cats.Traverse
import cats.data.State

object VendingMachine {

  type MachineContents = (Int, Int) // (coins, candies)

  type Machine = (Boolean, MachineContents)

  type Input = Int

  val Coin: Input = 1

  val Turn: Input = 2

  def coins(m: Machine): Int = m._2._1

  def candies(m: Machine): Int = m._2._2

  def locked(m: Machine): Boolean = m._1

  def unlock(m: Machine): Machine = m.copy(_1 = false)

  def lock(m: Machine): Machine = m.copy(_1 = true)

  def addCoin(m: Machine): Machine = m.copy(_2 = m._2.copy(_1 = m._2._1 + 1))

  def removeCandy(m: Machine): Machine = m.copy(_2 = m._2.copy(_2 = m._2._2 - 1))

  def acceptCoin(m: Machine): Machine =
    if (candies(m) == 0) m else unlock.andThen(addCoin)(m)

  def acceptTurn(m: Machine): Machine =
    if (locked(m)) m else lock.andThen(removeCandy)(m)

  def simulate(inputs: Seq[Input]): State[Machine, MachineContents] = {
    val updateFn: Input => Machine => Machine = { (input: Input) => (m: Machine) =>
      input match {
        case Coin => acceptCoin(m)
        case Turn => acceptTurn(m)
      }
    }

    State
      .empty[Machine, Unit]
      .flatMap(_ => Traverse[Seq].traverse(inputs)((i: Input) => State.modify(updateFn(i))))
      .get
      .map((m: Machine) => (coins(m), candies(m)))
  }

  // Start out with a vending machine of 10 coins and 5 candies and use it until there's only one candy left.
  def simulateExample(m: Machine = (true, (10, 5))): Machine = {
    val inputs                     = List(Coin, Turn, Coin, Turn, Coin, Turn, Coin, Turn)
    val (machine, machineContents) = simulate(inputs).run(m).value
    assert((14, 1) == machineContents)
    machine
  }

}
