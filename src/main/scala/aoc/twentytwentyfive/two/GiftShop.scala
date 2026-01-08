package aoc.twentytwentyfive.two

import aoc.*

object GiftShop extends InputContextProvider {

  type Id = String

  def parseInput(input: String): Seq[Id] =
    (for {
      part <- input.split(',')
      s"$start-$end" = part: @unchecked
      i <- start.toInt to end.toInt
    } yield i.toString)

  def isValid(id: Id): Boolean = {
    assert(2 <= id.length, "Expected `id` to be at least 2 characters.")
    val midpoint = Math.floorDiv(id.length, 2)
    id.substring(0, midpoint) != id.substring(midpoint)
  }

  def multiples(n: Int): Seq[Int] = {
    val midpoint = Math.floorDiv(n, 2)
    for {
      i <- 1 to midpoint if (0 == Math.floorMod(n, i))
    } yield i
  }

  def isValidLoosenedEdition(id: Id): Boolean =
    !multiples(id.length).exists { (n) =>
      id.grouped(n).toSet.size == 1
    }

  def main(args: Array[String]): Unit =
    time {
      val isAtleastTwo = args.headOption.exists(_.toBoolean)
      val izValid      = if (isAtleastTwo) isValidLoosenedEdition else isValid
      val invalidIdsSum = (for {
        id <- parseInput(input()) if !izValid(id)
        n = id.toLong
      } yield n).sum
      println(invalidIdsSum)
    }

}
