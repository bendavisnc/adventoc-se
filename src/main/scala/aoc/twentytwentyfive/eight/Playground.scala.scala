package aoc.twentytwentyfive.eight

import aoc.time
import aoc.InputContextProvider
import scala.collection.immutable.HashSet
import pprint.pprintln
import scala.annotation.tailrec
import cats.data.StateT

object Playground extends InputContextProvider {

  type JunctionBoxIndex = Int
  type JunctionBoxGroupIndex = Int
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

  case class Connections(connectionIndexToGroupIndex: Map[JunctionBoxIndex, JunctionBoxGroupIndex] = Map.empty,
                         connectionGroups: Vector[HashSet[JunctionBoxIndex] | Null] = Vector.empty,
                         connectionGroupsCount: Int = 0,
                         maxConnectionGroupSize: Int = 0
  )

  type EitherConnectResultOrA[A] = Either[ConnectResult, A]

  type ConnectionState = StateT[EitherConnectResultOrA, Connections, Unit]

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

  def coordDistances(coords: Vector[Coord3D], coordCombos: Seq[CoordIndexPair]): Vector[(CoordIndexPair, Distance)] =
    (for {
      (i, j) <- coordCombos
      d = distance(coords(i), coords(j))
    } yield ((i, j), d)).sortBy(_._2).toVector

  def connectionUpdate(coords: Vector[Coord3D], distances: Vector[(CoordIndexPair, Distance)], connectionLimit: Option[Int], i: Int): ConnectionState =
    StateT {
      case acc @ Connections(connectionIndexToGroupIndex,
                             connectionGroups,
                             connectionGroupsCount,
                             maxConnectionGroupSize
          ) =>
        if connectionLimit.contains(i) then {
          Left(ConnectionsUntilI(connections = connectionGroups.filterNot(_ == null)))
        } else if coords.size == maxConnectionGroupSize then {
          val ((coordIndexA, coordIndexB), _) = distances(i - 1)
          Left(ConnectionsUntilSize(lastConnection = (coords(coordIndexA), coords(coordIndexB))))
        } else {
          val ((a, b), _) = distances(i)
          val aGroupOpt =
            Option(a).flatMap(connectionIndexToGroupIndex.get(_).flatMap(i => Option(connectionGroups(i))))
          val bGroupOpt =
            Option(b).flatMap(connectionIndexToGroupIndex.get(_).flatMap(i => Option(connectionGroups(i))))
          (aGroupOpt, bGroupOpt) match {
            // new group for a and b
            case (None, None) => {
              val connectionGroupIndex = connectionGroupsCount
              Right(
                (acc.copy(
                   connectionIndexToGroupIndex = connectionIndexToGroupIndex
                     .+((a, connectionGroupIndex))
                     .+((b, connectionGroupIndex)),
                   connectionGroups = connectionGroups.appended(HashSet(a, b)),
                   connectionGroupsCount = connectionGroupsCount + 1
                 ),
                 ()
                )
              )
            }

            // b exists, connect a
            case (None, Some(bGroup)) => {
              val connectionGroupIndex = connectionIndexToGroupIndex(b)
              val connectionGroupsUpdated = connectionGroups.updated(connectionGroupIndex, bGroup.+(a))
              Right(
                acc.copy(
                  connectionIndexToGroupIndex = connectionIndexToGroupIndex
                    .+((a, connectionGroupIndex)),
                  connectionGroups = connectionGroupsUpdated,
                  maxConnectionGroupSize =
                    Math.max(maxConnectionGroupSize, connectionGroupsUpdated(connectionGroupIndex).size)
                ),
                ()
              )
            }
            // a exists, connect b
            case (Some(aGroup), None) => {
              val connectionGroupIndex = connectionIndexToGroupIndex(a)
              val connectionGroupsUpdated = connectionGroups.updated(connectionGroupIndex, aGroup.+(b))
              Right(
                acc.copy(
                  connectionIndexToGroupIndex = connectionIndexToGroupIndex
                    .+((b, connectionGroupIndex)),
                  connectionGroups = connectionGroupsUpdated,
                  maxConnectionGroupSize =
                    Math.max(maxConnectionGroupSize, connectionGroupsUpdated(connectionGroupIndex).size)
                ),
                ()
              )
            }

            // a and b exist in different groups, merge b into a
            case (Some(aGroup), Some(bGroup)) if aGroup != bGroup => {
              val connectionGroupIndex = connectionIndexToGroupIndex(a)
              val connectionIndexToGroupIndexUpdated = bGroup.foldLeft(connectionIndexToGroupIndex) { case (m, k) =>
                m.+((k, connectionGroupIndex))
              }
              val connectionGroupsUpdated =
                connectionGroups
                  .updated(connectionGroupIndex, aGroup.union(bGroup))
                  .updated(connectionIndexToGroupIndex(b), null)
              Right(
                acc.copy(
                  connectionIndexToGroupIndex = connectionIndexToGroupIndexUpdated,
                  connectionGroups = connectionGroupsUpdated,
                  maxConnectionGroupSize =
                    Math.max(maxConnectionGroupSize, connectionGroupsUpdated(connectionGroupIndex).size)
                ),
                ()
              )
            }

            case _ => Right(acc, ())
          }
        }
    }

  def connect(coords: Vector[Coord3D], connectionLimit: Option[Int] = None): ConnectResult = {
    val coordCombos = allCoordCombos(coords.size)
    val distances = coordDistances(coords, coordCombos)
    val updateFn = connectionUpdate(coords, distances, connectionLimit, _)
 
    val program: ConnectionState =
      coordCombos.indices.foldLeft(StateT.pure[EitherConnectResultOrA, Connections, Unit](())) { (acc, i) =>
        acc.flatMap(_ => updateFn(i))
      }
    program.run(Connections()).swap.getOrElse(throw new Exception("`connect` state folding failed."))
  }

  def main(args: Array[String]): Unit =
    time {
      args.headOption match {
        case Some(s"--connection-limit=${c}") => Option(c.toInt)
        case Some("--connect-all")            => None
        case Some(unrecognizedCliParam) => throw new Exception(s"Unrecognized cli param, `${unrecognizedCliParam}`.")
        case None                       => Option(10)
      } match {
        case Some(connectionLimit) => {
          val ConnectionsUntilI(connections) =
            connect(coords = parseInput(input()), connectionLimit = Option(connectionLimit)): @unchecked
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
