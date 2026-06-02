package aoc.twentytwentyfive.ten

import Machine.*
import cats.syntax.all.*

object Machine {

  type Lights   = Seq[Boolean]
  type Button   = Seq[Int]
  type Buttons  = Seq[Button]
  type Joltages = Seq[Int]

  val onChar  = '#'
  val offChar = '.'

  def stringToLights(s: String): Lights =
    s.map(c =>
      c match {
        case `onChar`  => true
        case `offChar` => false
        case _         => throw new Exception(s"Unexpected on/off character, `${s}`")
      }
    )

  def stringToButtons(s: String): Buttons =
    val buttonRegex = "(?<=\\().*?(?=\\))".r
    buttonRegex
      .findAllIn(s)
      .toSeq
      .map(buttonRaw => {
        buttonRaw.split(",").map(_.toInt)
      })

  def stringToJoltages(s: String): Joltages =
    s.split(",").map(_.toInt)

  def stringToMachine(s: String): Machine = {
    val lightsDiagramRegex   = "(?<=\\[).*(?=\\])".r
    val buttonsRegex         = "(?<=\\]).*(?=\\{)".r
    val joltagesDiagramRegex = "(?<=\\{).*(?=\\})".r

    type ParseAttempt = String => Option[(String, String, String)]
    val parseAttempt: ParseAttempt = (lightsDiagramRegex.findFirstIn,
                                      buttonsRegex.findFirstIn,
                                      joltagesDiagramRegex.findFirstIn
    ).tupled.andThen(_.tupled)

    parseAttempt(s) match {
      case Some((lightsDiagramStr, buttonsStr, joltagesDiagramStr)) =>
        Machine(lightsDiagram = stringToLights(lightsDiagramStr),
                buttons = stringToButtons(buttonsStr),
                joltagesDiagram = stringToJoltages(joltagesDiagramStr)
        )

      case _ => throw new Exception(s"Can't parse `${s}`")
    }
  }

  def apply(s: String): Machine = stringToMachine(s)
}

case class Machine(lightsDiagram: Lights, buttons: Buttons, joltagesDiagram: Joltages)
