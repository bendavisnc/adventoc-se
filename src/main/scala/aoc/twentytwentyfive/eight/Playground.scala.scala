package aoc.twentytwentyfive.eight

import aoc.time
import aoc.InputContextProvider
import scala.collection.immutable.HashSet
import pprint.pprintln
import scala.annotation.tailrec

object Playground extends InputContextProvider {

  type JunctionBoxIndex = Int
  type CoordIndexPair = (JunctionBoxIndex, JunctionBoxIndex)
  type Coord3D = (Long, Long, Long)
  type Distance = Double
  type JunctionBoxes = HashSet[JunctionBoxIndex]

  sealed trait ConnectResult {
    def connections: Seq[JunctionBoxes] = ???
    def lastConnection: (Coord3D, Coord3D) = ???
  }

  case class ConnectionsUntilI(override val connections: Seq[JunctionBoxes]) extends ConnectResult

  case class ConnectionsUntilSize(override val lastConnection: (Coord3D, Coord3D)) extends ConnectResult

  def parseInput(input: String): Vector[Coord3D] =
    input.linesIterator.toSeq.map { case s"${a},${b},${c}" =>
      (a.toLong, b.toLong, c.toLong)
    }.toVector

  def allCoordCombos(n: Int): Seq[CoordIndexPair] =
    for {
      i <- Range(0, n)
      j <- Range(0, i)
    } yield (i, j)

  def distance(a: Coord3D, b: Coord3D): Distance =
    (a, b) match {
      case ((x1, y1, z1), (x2, y2, z2)) =>
        Math.pow(Math.pow(x1 - x2, 2) + Math.pow(y1 - y2, 2) + Math.pow(z1 - z2, 2), 0.5)
    }

  def coordDistances(coords: Vector[Coord3D], coordCombos: Seq[CoordIndexPair]): Seq[(CoordIndexPair, Distance)] =
    (for {
      (i, j) <- coordCombos
      d = distance(coords(i), coords(j))
    } yield ((i, j), d)).sortBy(_._2)

  def connect(coords: Vector[Coord3D], connectionCount: Option[Int] = None): ConnectResult = {
    val coordCount = coords.size
    val coordCombos = allCoordCombos(coordCount)
    val coordDistancez = coordDistances(coords, coordCombos)
    @tailrec
    def loop(i: Int,
             connections: Map[Int, Int],
             connectionGroups: Vector[HashSet[Int] | Null],
             connectionGroupsCount: Int,
             maxConnectionGroupSize: Int
    ): ConnectResult = {
      if connectionCount.contains(i) then {
        ConnectionsUntilI(connections = connectionGroups.filterNot(_ == null))
      } else if coordCount == maxConnectionGroupSize then {
        val ((coordIndexA, coordIndexB), _) = coordDistancez(i - 1)
        ConnectionsUntilSize(lastConnection = (coords(coordIndexA), coords(coordIndexB)))
      } else {
        val ((a, b), _) = coordDistancez(i)
        val aGroupOpt = Option(a).flatMap(connections.get(_).flatMap(i => Option(connectionGroups(i))))
        val bGroupOpt = Option(b).flatMap(connections.get(_).flatMap(i => Option(connectionGroups(i))))

        assert(aGroupOpt != Some(null))
        assert(bGroupOpt != Some(null))
        (aGroupOpt, bGroupOpt) match {
          // new group for a and b
          case (None, None) => {
            val connectionGroupIndex = connectionGroupsCount
            loop(
              i = i + 1,
              connections = connections
                .+((a, connectionGroupIndex))
                .+((b, connectionGroupIndex)),
              connectionGroups = connectionGroups.appended(HashSet(a, b)),
              connectionGroupsCount = connectionGroupsCount + 1,
              maxConnectionGroupSize = maxConnectionGroupSize
            )
          }
          // b exists, connect a
          case (None, Some(bGroup)) => {
            val connectionGroupIndex = connections(b)
            val connectionGroupsUpdated =
              connectionGroups.updated(connectionGroupIndex,
                                       Option(connectionGroups(connectionGroupIndex)).getOrElse(HashSet.empty).+(a)
              )
            loop(
              i = i + 1,
              connections = connections.+((a, connectionGroupIndex)),
              connectionGroups = connectionGroupsUpdated,
              connectionGroupsCount = connectionGroupsCount,
              maxConnectionGroupSize =
                Math.max(maxConnectionGroupSize, connectionGroupsUpdated(connectionGroupIndex).size)
            )
          }
          // a exists, connect b
          case (Some(aGroup), None) => {
            val connectionGroupIndex = connections(a)
            val connectionGroupsUpdated =
              connectionGroups.updated(connectionGroupIndex,
                                       Option(connectionGroups(connectionGroupIndex)).getOrElse(HashSet.empty).+(b)
              )
            loop(
              i = i + 1,
              connections = connections.+((b, connectionGroupIndex)),
              connectionGroups = connectionGroupsUpdated,
              connectionGroupsCount = connectionGroupsCount,
              maxConnectionGroupSize =
                Math.max(maxConnectionGroupSize, connectionGroupsUpdated(connectionGroupIndex).size)
            )
          }

          // a and b exist in different groups, merge b into a
          case (Some(aGroup), Some(bGroup)) if aGroup != bGroup => {
            val connectionGroupIndex = connections(a)
            val bGroupp = connectionGroups(connections(b))
            val connectionsUpdated = bGroupp.foldLeft(connections) { case (acc, k) =>
              acc.+((k, connectionGroupIndex))
            }
            val connectionGroupsUpdated =
              connectionGroups
                .updated(connectionGroupIndex,
                         Option(connectionGroups(connectionGroupIndex)).getOrElse(HashSet.empty).union(bGroupp)
                )
                .updated(connections(b), null)
            loop(
              i = i + 1,
              connections = connectionsUpdated,
              connectionGroups = connectionGroupsUpdated,
              connectionGroupsCount = connectionGroupsCount,
              maxConnectionGroupSize =
                Math.max(maxConnectionGroupSize, connectionGroupsUpdated(connectionGroupIndex).size)
            )
          }

          // a and b already connected, do nothing
          case _ =>
            loop(
              i = i + 1,
              connections = connections,
              connectionGroups = connectionGroups,
              connectionGroupsCount = connectionGroupsCount,
              maxConnectionGroupSize = maxConnectionGroupSize
            )
        }
      }

    }
    loop(
      i = 0,
      connections = Map.empty,
      connectionGroups = Vector.empty,
      connectionGroupsCount = 0,
      maxConnectionGroupSize = 0
    )

  }

  def main(args: Array[String]): Unit =
    time {
      args.headOption match {
        case Some(s"--connection-count=${c}") => Option(c.toInt)
        case Some("--connect-all")            => None
        case Some(unrecognizedCliParam) => throw new Exception(s"Unrecognized cli param, `${unrecognizedCliParam}`.")
        case None                       => Option(10)
      } match {
        case Some(connectionCount) => {
          val ConnectionsUntilI(connections) =
            connect(coords = parseInput(input()), connectionCount = Option(connectionCount)): @unchecked
          val top3 = connections.sortBy(_.size * -1).take(3)
          val product = top3.map(_.size).foldLeft(1)(_ * _)
          println(product)
        }

        case None => {
          val ConnectionsUntilSize(((x1, _, _), (x2, _, _))) = connect(coords = parseInput(input())): @unchecked
          val product = x1 * x2
          println(product)
        }
      }

    }

}
