package aoc.twentytwentyfive.six

import aoc.*
import pprint.pprintln
import aoc.twentytwentyfive.six.TrashCompactor.ProcessStepKey.*

object TrashCompactor extends InputContextProvider {

  type Grid = Seq[Seq[String]]

  type Operator = (Long, Long) => Long

  enum ProcessStepKey:
    case Operator, Operands, Results

  type ProcessStep = Map[ProcessStepKey, IterableOnce[_]]

  def parseInput(input: String): Grid =
    input.linesIterator.map(row => row.split("\\s+").filter(!_.isEmpty()).toList).toList

  def parseInputKeepWhiteSpace(input: String): Grid =
    input.linesIterator.map(row => row.toList.map(_.toString)).toList

  def gridRowsColumnsSwitch(grid: Grid): Grid =
    grid.head.indices
      .map(rowIndex => {
        grid.indices
          .map(columnIndex => {
            grid(columnIndex)(rowIndex)
          })
          .toList
      })
      .toList

  def processMathOps(grid: Grid): Seq[Long] =
    grid.map(_.reverse).map { case op :: operands =>
      operands.map(_.toLong).reduce(stringToOperator(op))
    }

  def stringToOperator(s: String): Operator =
    s match {
      case "+" => _ + _
      case "*" => _ * _
      case _   => null
    }

  def columnToOperator(column: Seq[String]): Option[Operator] =
    column.headOption.map(_.trim).filter(_.nonEmpty).flatMap(s => Option(stringToOperator(s)))

  def columnToOperand(column: Seq[String]): Option[Long] =
    column.mkString.trim() match {
      case s if s.nonEmpty => s.toLongOption
      case _               => None
    }

  def processMathStep(acc: ProcessStep, column: Seq[String]): ProcessStep =
    (acc(Operator), acc(Operands), acc(Results), columnToOperator(column), columnToOperand(column.reverse)) match {
      case (Some(op: Operator), operands: List[Long], results: List[Long], _, _) =>
        Map(Operands -> List.empty, Operator -> None)
          .updated(Results,
                   results
                     .prepended(
                       operands.reduce(op)
                     )
          )
      case (_, _, _, Some(op: Operator), _) =>
        acc
          .updated(Operator, Some(op))
          .updatedWith(Operands) { case Some(operands: List[Long]) =>
            Some(operands.concat(columnToOperand(column.tail.reverse)))
          }
      case (_, _, _, _, Some(operand)) =>
        acc.updatedWith(Operands) { case Some(operands: List[Long]) =>
          Some(operands.prepended(operand))
        }
    }

  def processMathOpsRightToLeft(grid: Grid): Seq[Long] =
    val initialState: ProcessStep = Map(Operands -> List.empty, Operator -> None, Results -> List.empty)
    val columns: Seq[Seq[String]] = grid.map(_.reverse).reverse.appended(Seq.empty)
    val Some(results: Seq[Long]) = columns.foldLeft(initialState)(processMathStep).get(Results)
    results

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
