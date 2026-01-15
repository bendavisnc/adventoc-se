package aoc.twentytwentyfive.six

import aoc.*

object TrashCompactor extends InputContextProvider {

  type Grid = Seq[Seq[String]]

  def parseInput(input: String): Grid =
    input.linesIterator.map(row => row.split("\\s+").filter(!_.isEmpty()).toList).toList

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

  def stringToOperator(s: String): (Long, Long) => Long =
    s match {
      case "+" => _ + _
      case "*" => _ * _
    }

  def main(args: Array[String]): Unit =
    time {
      println(processMathOps(gridRowsColumnsSwitch(parseInput(input()))).sum)
    }
}
