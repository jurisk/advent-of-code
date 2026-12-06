package jurisk.adventofcode.y2026

import jurisk.algorithms.graph.GraphAlgorithms
import jurisk.algorithms.pathfinding.Dijkstra
import jurisk.collections.immutable.SetOfTwo
import jurisk.utils.FileInput._
import jurisk.utils.Parsing.StringOps

object Advent06 {
  final case class LightId(value: Int) extends AnyVal {
    override def toString: String = s"L$value"
  }

  object LightId {
    def parse(s: String): LightId            = LightId(s.trim.toInt)
    implicit def ordering: Ordering[LightId] = Ordering.by(_.value)
  }

  type Input = List[IsConnectedTo]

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

  def part1(data: Input): Int = {
    val edges   =
      data.flatMap(c => c.connectedLights.map(o => SetOfTwo(c.lightId, o)))
    val graph   = GraphAlgorithms.createAdjacencyMapUndirected(edges)
    val corners = graph
      .filter { case (_, v) =>
        v.size == 2
      }
      .map { case (k, _) => k }
      .toSet

    assert(corners.size == 4, s"Expected 4 corners but got $corners")
    println(corners)
    println(graph)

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

  def part2(data: Input): Int =
    0

  def parseFile(fileName: String): Input =
    parse(readFileText(fileName))

  def fileName(suffix: String): String =
    s"2026/06$suffix.txt"

  def main(args: Array[String]): Unit = {
    val realData: Input = parseFile(fileName(""))

    println(s"Part 1: ${part1(realData)}")
    println(s"Part 2: ${part2(realData)}")
  }
}
