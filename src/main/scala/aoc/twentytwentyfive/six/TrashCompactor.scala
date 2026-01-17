package aoc.twentytwentyfive.six

import aoc.*
import pprint.pprintln
import scala.util.Try

object TrashCompactor extends InputContextProvider {

  type Grid = Seq[Seq[String]]

  type Operator = (Long, Long) => Long

  case class ProcessStep(operator: Option[Operator] = None, operands: List[Long] = Nil, results: List[Long] = Nil)

  def parseInput(input: String): Grid =
    input.linesIterator.map(row => row.split("\\s+").filter(!_.isEmpty()).toList).toList

  def parseInputKeepWhiteSpace(input: String): Grid =
    input.linesIterator.map(row => row.toList.map(_.toString)).toList

  def gridRowsColumnsSwitch(grid: Grid): Grid =
    grid.transpose

  def processMathOps(grid: Grid): Seq[Long] =
    grid.map(_.reverse).map { case op :: operands =>
      operands.map(_.toLong).reduce(stringToOperator(op))
    }

  def stringToOperator(s: String): Operator =
    s match {
      case "+" => _ + _
      case "*" => _ * _
    }

  def columnToOperator(column: Seq[String]): Option[Operator] =
    column.headOption.map(_.trim).filter(_.nonEmpty).flatMap(s => Try(stringToOperator(s)).toOption)

  def columnToOperand(column: Seq[String]): Option[Long] =
    column.mkString.trim() match {
      case s if s.nonEmpty => s.toLongOption
      case _               => None
    }

  def processMathStep(acc: ProcessStep, column: Seq[String]): ProcessStep =
    (acc, columnToOperator(column), columnToOperand(column.reverse)): @unchecked match {
      case (ProcessStep(Some(op), operandsAcc, resultsAcc), _, _) =>
        ProcessStep().copy(results = resultsAcc.prepended(operandsAcc.reduce(op)))
      case (_, Some(op: Operator), _) =>
        acc.copy(operator = Some(op), operands = acc.operands.prependedAll(columnToOperand(column.tail.reverse)))
      case (_, _, Some(operand)) =>
        acc.copy(operands = acc.operands.prepended(operand))
    }

  def processMathOpsRightToLeft(grid: Grid): Seq[Long] =
    val initialState: ProcessStep = ProcessStep()
    val columns: Seq[Seq[String]] = grid.map(_.reverse).reverse.appended(Seq.empty)
    columns.foldLeft(initialState)(processMathStep).results

  def main(args: Array[String]): Unit =
    time {
      val rightToLeft = args.headOption.exists(_.toBoolean)
      val results = if rightToLeft then {
        processMathOpsRightToLeft(gridRowsColumnsSwitch(parseInputKeepWhiteSpace(input())))
      } else {
        processMathOps(gridRowsColumnsSwitch(parseInput(input())))
      }
      println(results.sum)
    }
}
