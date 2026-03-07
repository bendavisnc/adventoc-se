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
    if candies(m) == 0 then m else unlock.andThen(addCoin)(m)

  def acceptTurn(m: Machine): Machine =
    if locked(m) then m else lock.andThen(removeCandy)(m)

  def simulate(inputs: Seq[Input]): State[Machine, MachineContents] = {
    def step(input: Input, machine: Machine): Machine =
      input match
        case Coin => acceptCoin(machine)
        case Turn => acceptTurn(machine)

    type StateMachine[X] = State[Machine, X]

    (Traverse[Seq]
      .traverse(inputs)(step.curried.andThen(State.modify)): StateMachine[Seq[Unit]]).get
      .map((m: Machine) => (coins(m), candies(m)))
  }

  // Start out with a vending machine of 10 coins and 5 candies and use it until there's only one candy left.
  @main def simulateExample(isLocked: Boolean = true,
                            coins: Int = 10,
                            candies: Int = 5,
                            inputs: Int*
  ): Machine = {
    val inputz: Seq[Int] =
      if inputs.isEmpty then List(Coin, Turn, Coin, Turn, Coin, Turn, Coin, Turn) else inputs
    val m                           = (isLocked, (coins, candies))
    val (machine, (coinz, candiez)) = simulate(inputz).run(m).value
    assert(coinz == coins + inputz.filter(_ == Coin).size)
    assert(candies == candies - inputz.filter(_ == Turn).size)
    machine
  }

}
