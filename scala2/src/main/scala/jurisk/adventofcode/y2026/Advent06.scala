package jurisk.adventofcode.y2026

import cats.implicits.catsSyntaxOptionId
import cats.implicits.none
import cats.implicits.toFunctorOps
import jurisk.algorithms.graph.GraphAlgorithms
import jurisk.algorithms.pathfinding.Dijkstra
import jurisk.collections.immutable.SetOfTwo
import jurisk.geometry.Coords2D
import jurisk.geometry.Field2D
import jurisk.utils.FileInput._
import jurisk.utils.Parsing.StringOps

import scala.annotation.tailrec
import jurisk.geometry.Coordinates2D
import jurisk.utils.CollectionOps.OptionOps

object Advent06 {
  final case class LightId(value: Int) extends AnyVal {
    override def toString: String = s"L$value"
  }

  object LightId {
    def parse(s: String): LightId            = LightId(s.trim.toInt)
    implicit def ordering: Ordering[LightId] = Ordering.by(_.value)
  }

  type Input                         = List[IsConnectedTo]
  type Graph                         = Map[LightId, Set[LightId]]
  private type IncompleteArrangement = Field2D[Option[LightId]]
  private type CompleteArrangement   = Field2D[LightId]

  val RealKnownPositions: Map[LightId, Coordinates2D[Int]] = Map(
    LightId(1) -> Coords2D.of(47, 30),
    LightId(2) -> Coords2D.of(29, 59),
    LightId(3) -> Coords2D.of(56, 35),
  )

  val RealFindPositionFor: LightId = LightId(2026)

  final case class IsConnectedTo(
    lightId: LightId,
    connectedLights: List[LightId],
  )

  private object IsConnectedTo {
    def parse(s: String): IsConnectedTo = {
      val (id, connected) = s.splitPairUnsafe('-')
      IsConnectedTo(
        LightId.parse(id),
        connected.parseCommaSeparatedList(LightId.parse),
      )
    }
  }

  def parse(input: String): Input =
    input.parseLines(IsConnectedTo.parse)

  private def createGraph(data: Input): Graph = {
    val edges =
      data.flatMap(c => c.connectedLights.map(o => SetOfTwo(c.lightId, o)))
    GraphAlgorithms.createAdjacencyMapUndirected(edges)
  }

  private def findCorners(graph: Graph): Set[LightId] = {
    val corners = graph
      .filter { case (_, v) =>
        v.size == 2
      }
      .map { case (k, _) => k }
      .toSet

    assert(corners.size == 4, s"Expected 4 corners but got $corners")

    corners
  }

  def part1(data: Input): Int = {
    val graph   = createGraph(data)
    val corners = findCorners(graph)

    val distancesFromAllCorners = corners.toList
      .flatMap { c =>
        val res = Dijkstra
          .dijkstraAll[LightId, Int](c, v => graph(v).map(v2 => (v2, 1)))
          .toList
          .map { case (k, (_, v2)) => (k, v2) }
          .sortBy(_._1)
        println(s"$c: ${res.size} $res")
        res
      }

    println(distancesFromAllCorners.size)

    val temp = distancesFromAllCorners
      .groupBy { case (k, _) => k }
      .toList
      .map { case (k, v) =>
        (k, v.map(_._2))
      }

    println(s"$temp")

    val temp2 = temp
      .map { case (k, v) =>
        (k, v.min)
      }

    val center = temp2
      .maxBy(_._2)
      ._1

    println(s"Center: $center")

    val doubleCheck = for {
      corner  <- corners
      distance =
        Dijkstra
          .dijkstraWithIdenticalCosts[LightId, Int](corner, graph, _ == center)
          .map { case (_, v) =>
            v
          }
    } yield distance

    assert(
      doubleCheck.size == 1,
      s"Got non-identical costs for distance to corners: $doubleCheck",
    )

    center.value
  }

  private def determineGraphSize(graph: Graph): Int = {
    val candidate = Math.sqrt(graph.size.toDouble).round.toInt
    assert(
      candidate * candidate == graph.size,
      s"Expected a valid square graph but got $graph",
    )
    candidate
  }

  private def shiftPositions(
    nominal: CompleteArrangement,
    input: Map[LightId, Coords2D],
  ): Option[CompleteArrangement] = {

    val here = input.keySet.map { l =>
      l -> nominal.findCoordsByValue(l).orFail
    }.toMap

    println(s"Input: $input\nHere: $here")

    val diffs = input.keySet.map { c =>
      c -> (input(c) - here(c))
    }.toMap

    println(s"Diffs: $diffs")

    val valuesSet = diffs.values.toSet

    if (valuesSet.size == 1) {
      val List(value) = valuesSet.toList
      nominal.updatedTopLeft(value).some
    } else {
      none
    }
  }

  @tailrec
  private def arrange(
    graph: Graph,
    soFar: IncompleteArrangement,
    remaining: Set[LightId],
  ): Option[CompleteArrangement] = {
    val newPositions = soFar.filterCoordsByValue(none).flatMap { c =>
      // For each empty spot figure out its neighbouring coordinates
      val neighbours     = soFar.neighboursFor(c, includeDiagonal = false)
      val suitableLights = remaining.filter { light =>
        neighbours.forall { n =>
          soFar.atOrElse(n, none) match {
            case None    => true
            case Some(v) => graph(light).contains(v)
          }
        }
      }

      // Attempt to find a vertex from remaining that fits there
      if (suitableLights.size == 1) {
        // If there is only one such vertex, this must be the right location
        val List(suitable) = suitableLights.toList
        (c, suitable).some
      } else {
        // Something doesn't fit, this arrangement won't work
        none
      }
    }

    val placed         = newPositions.map(_._2).toSet
    val stillRemaining = remaining -- placed

    val result = newPositions.foldLeft(soFar) { case (acc, (c, l)) =>
      acc.updatedAtUnsafe(c, l.some)
    }

    if (placed.isEmpty) {
      none
    } else if (stillRemaining.isEmpty) {
      println(s"Placed all, actually, done")
      result.map(_.orFail).some
    } else {
      arrange(graph, result, stillRemaining)
    }
  }

  def part2(
    data: Input,
    knownPositions: Map[LightId, Coords2D],
    findPositionFor: LightId,
  ): Coords2D = {
    val graph   = createGraph(data)
    val size    = determineGraphSize(graph)
    val corners = findCorners(graph)

    val cornerArrangements = corners.toList.permutations.toList
    val arrangements       = cornerArrangements.flatMap { cornerArrangement =>
      val nw =
        cornerArrangement.headOption.orFail
      graph(nw) map { neighbour =>
        (cornerArrangement, neighbour)
      }
    }

    def attemptToArrangeUsingCorners(
      corners: List[LightId],
      nwNeighbour: LightId,
    ): Option[CompleteArrangement] = {
      // This is not the most optimal, to be honest, we could do less permutations and instead arrange once and then rotate / mirror, but this was easier

      val List(nw, ne, se, sw) = corners
      val remaining            = graph.keySet -- corners.toSet - nwNeighbour
      val field                = Field2D
        .ofSize[Option[LightId]](size, size, none)
        .updatedAtUnsafe(Coords2D.of(0, 0), nw.some)
        .updatedAtUnsafe(
          Coords2D.of(size - 1, 0),
          ne.some,
        )
        .updatedAtUnsafe(Coords2D.of(size - 1, size - 1), se.some)
        .updatedAtUnsafe(Coords2D.of(0, size - 1), sw.some)
        .updatedAtUnsafe(Coords2D.of(1, 0), nwNeighbour.some)

      arrange(graph, field, remaining).flatMap { arrangement =>
        shiftPositions(arrangement, knownPositions)
      }
    }

    @tailrec
    def f(remainingTries: List[(List[LightId], LightId)]): Coords2D =
      remainingTries match {
        case Nil           => "Failed to find a solution".fail
        case (hC, hN) :: t =>
          attemptToArrangeUsingCorners(hC, hN) match {
            case None        => f(t)
            case Some(found) =>
              found
                .findCoordsByValue(findPositionFor)
                .orFail
          }
      }

    f(arrangements)
  }

  def parseFile(fileName: String): Input =
    parse(readFileText(fileName))

  def fileName(suffix: String): String =
    s"2026/06$suffix.txt"

  def main(args: Array[String]): Unit = {
    val realData: Input = parseFile(fileName(""))

    println(s"Part 1: ${part1(realData)}")
    println(
      s"Part 2: ${part2(realData, RealKnownPositions, RealFindPositionFor)}"
    )
  }
}
