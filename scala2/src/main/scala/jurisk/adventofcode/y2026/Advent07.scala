package jurisk.adventofcode.y2026

import cats.implicits.catsSyntaxOptionId
import jurisk.adventofcode.y2026.Advent07.Name.Shovel
import jurisk.geometry.Coords2D
import jurisk.utils.FileInput._
import jurisk.utils.Parsing.StringOps

import scala.annotation.tailrec

object Advent07 {
  type Input     = List[Instruction]
  type Locations = Map[Name, Coords2D]

  sealed trait Name extends Product with Serializable
  object Name {
    case object Shovel                         extends Name
    final case class LocationId(value: String) extends Name {
      require(
        value.nonEmpty && value.forall(c => c >= 'A' && c <= 'Z'),
        s"Name must be uppercase letters only: $value",
      )
    }

    def parse(s: String): Name =
      s match {
        case "SHOVEL" => Shovel
        case other    => LocationId(other)
      }
  }

  sealed trait Instruction extends Product with Serializable {
    def name: Name
    def determineIfPossible(knownLocations: Locations): Option[Coords2D]
  }

  object Instruction {
    final case class At(name: Name, coords: Coords2D)      extends Instruction {
      def determineIfPossible(knownLocations: Locations): Option[Coords2D] =
        coords.some
    }
    final case class Offset(name: Name, delta: Coords2D, from: Name)
        extends Instruction {
      def determineIfPossible(knownLocations: Locations): Option[Coords2D] =
        knownLocations.get(from) map { found =>
          found + delta
        }
    }
    final case class Between(name: Name, a: Name, b: Name) extends Instruction {
      def determineIfPossible(knownLocations: Locations): Option[Coords2D] =
        for {
          aCoords <- knownLocations.get(a)
          bCoords <- knownLocations.get(b)
          sum      = aCoords + bCoords
          _        = assert(sum.x % 2 == 0 && sum.y % 2 == 0)
        } yield Coords2D.of(sum.x / 2, sum.y / 2)
    }

    def parse(s: String): Instruction =
      s match {
        case s"$name is at $coords"        =>
          At(Name.parse(name), Coords2D.parse(coords))
        case s"$name is between $a and $b" =>
          Between(Name.parse(name), Name.parse(a), Name.parse(b))
        case s"$name is $delta from $from" =>
          Offset(Name.parse(name), Coords2D.parse(delta), Name.parse(from))
        case _                             => s.failedToParse
      }
  }

  def parse(input: String): Input =
    input.parseLines(Instruction.parse)

  private def determineLocation(
    name: Name,
    input: Input,
    knownLocations: Locations,
  ): Option[Coords2D] =
    input.find(_.name == name).flatMap { instruction =>
      instruction.determineIfPossible(knownLocations)
    }

  @tailrec
  private def solve(
    data: Input,
    knownSoFar: Locations,
    yetToFind: Set[Name],
    findWhat: Name,
  ): Coords2D = {
    val newlyFound = yetToFind.flatMap { name =>
      determineLocation(name, data, knownSoFar) map { found =>
        name -> found
      }
    }.toMap

    println(s"Newly found: $newlyFound")

    if (newlyFound.isEmpty) {
      println(s"Known so far: $knownSoFar")
      println(s"Yet to find: $yetToFind")
    }

    assert(newlyFound.nonEmpty)

    val joint = knownSoFar ++ newlyFound
    joint.get(findWhat) match {
      case Some(found) => found
      case None        =>
        solve(data, joint, yetToFind -- newlyFound.keySet, findWhat)
    }
  }

  def part1(data: Input): Coords2D =
    solve(data, Map.empty, data.map(_.name).toSet, Shovel)

  def part2(data: Input): Coords2D =
    solve(data, Map.empty, data.map(_.name).toSet, Name.parse("X"))

  def parseFile(fileName: String): Input =
    parse(readFileText(fileName))

  def fileName(suffix: String): String =
    s"2026/07$suffix.txt"

  def main(args: Array[String]): Unit = {
    val realData: Input = parseFile(fileName(""))

    println(s"Part 1: ${part1(realData)}")
    println(s"Part 2: ${part2(realData)}")
  }
}
