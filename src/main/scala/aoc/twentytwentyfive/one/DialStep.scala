package aoc.twentytwentyfive.one

case class DialStep(amount: Int) {}

object DialStep {
  def apply(s: String): DialStep =
    s match {
      case s"L$value" => DialStep(amount = -1 * value.toInt)
      case s"R$value" => DialStep(amount = value.toInt)
      case _          => throw Exception(s"Can't parse `Dialstep` from `$s`.")
    }
}
