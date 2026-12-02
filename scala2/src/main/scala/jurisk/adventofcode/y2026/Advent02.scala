package jurisk.adventofcode.y2026

import cats.implicits._
import jurisk.adventofcode.y2026.Advent02.Waypoint.Pattern
import jurisk.math.absForWrappingAround
import jurisk.utils.CollectionOps.IterableOps
import jurisk.utils.FileInput._
import jurisk.utils.Parsing.StringOps
import org.scalatest.matchers.should.Matchers._

import scala.annotation.tailrec
import scala.collection.immutable.ArraySeq

object Advent02 {
  type Input = List[Waypoint]
  type N     = Int

  sealed trait Waypoint extends Product with Serializable
  object Waypoint {
    case object Red    extends Waypoint
    case object Orange extends Waypoint
    case object Yellow extends Waypoint
    case object Green  extends Waypoint
    case object Blue   extends Waypoint
    case object Violet extends Waypoint

    val Pattern: ArraySeq[Waypoint] =
      ArraySeq(Red, Orange, Yellow, Green, Blue, Violet)

    val Initial: Waypoint = Red

    def parse(ch: Char): Waypoint =
      ch match {
        case 'r' => Red
        case 'o' => Orange
        case 'y' => Yellow
        case 'g' => Green
        case 'b' => Blue
        case 'v' => Violet
        case _   => ch.toString.failedToParse
      }
  }

  def parse(input: String): Input =
    input.map(Waypoint.parse).toList

  private def distance(a: Waypoint, b: Waypoint): N =
    if (a == b) {
      Pattern.length
    } else {
      val ai = Pattern.indexOf(a)
      val bi = Pattern.indexOf(b)
      absForWrappingAround(bi - ai, Pattern.length)
    }

  @tailrec
  private def solve1(current: Waypoint, acc: N, rem: List[Waypoint]): N =
    rem match {
      case h :: t => solve1(h, acc + distance(current, h), t)
      case Nil    => acc
    }

  def part1(data: Input): N =
    solve1(Waypoint.Initial, 0, data)

  @tailrec
  private def solve2(current: Waypoint, acc: N, counts: Map[Waypoint, N]): N =
    if (counts.isEmpty) {
      acc
    } else {
      counts.get(current) match {
        case None               =>
          val best      = counts.keys.maxBy(distance(current, _))
          val bestCount = counts.getOrElse(best, 0)
          solve2(
            best,
            acc + distance(current, best) + (bestCount - 1) * Pattern.length,
            counts - best,
          )
        case Some(currentCount) =>
          solve2(current, acc + currentCount * Pattern.length, counts - current)
      }
    }

  def part2(data: Input): N = {
    val counts = data.counts
    solve2(Waypoint.Initial, 0, counts)
  }

  def parseFile(fileName: String): Input =
    parse(readFileText(fileName))

  def fileName(suffix: String): String =
    s"2026/02$suffix.txt"

  def main(args: Array[String]): Unit = {
    val realData: Input = parseFile(fileName(""))

    println(s"Part 1: ${part1(realData)}")
    println(s"Part 2: ${part2(realData)}")
  }
}
