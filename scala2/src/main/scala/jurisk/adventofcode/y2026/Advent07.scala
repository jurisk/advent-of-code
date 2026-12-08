package jurisk.adventofcode.y2026

import cats.implicits.catsSyntaxOptionId
import cats.implicits.none
import com.microsoft.z3.RealExpr
import jurisk.adventofcode.y2026.Advent07.Name.Shovel
import jurisk.geometry.Coords2D
import jurisk.optimization.ImplicitConversions.RichArithExprIntSort
import jurisk.optimization.ImplicitConversions.RichExpr
import jurisk.optimization.Optimizer
import jurisk.utils.FileInput._
import jurisk.utils.Parsing.StringOps

import scala.annotation.tailrec

object Advent07 {
  type Input     = List[Instruction]
  type Locations = Map[Name, Coords2D]

  sealed trait Name extends Product with Serializable
  object Name {
    case object Shovel                         extends Name {
      override def toString: String = "SHOVEL"
    }
    final case class LocationId(value: String) extends Name {
      require(
        value.nonEmpty && value.forall(c => c >= 'A' && c <= 'Z'),
        s"Name must be uppercase letters only: $value",
      )

      override def toString: String = value
    }

    def parse(s: String): Name =
      s match {
        case "SHOVEL" => Shovel
        case other    => LocationId(other)
      }
  }

  sealed trait Instruction extends Product with Serializable {
    def name: Name
    def determineIfPossible(
      forWhat: Name,
      knownLocations: Locations,
    ): Option[Coords2D]
  }

  object Instruction {
    final case class At(name: Name, coords: Coords2D) extends Instruction {
      def determineIfPossible(
        forWhat: Name,
        knownLocations: Locations,
      ): Option[Coords2D] =
        if (forWhat == name) {
          coords.some
        } else {
          none
        }
    }
    final case class Offset(name: Name, delta: Coords2D, from: Name)
        extends Instruction {
      def determineIfPossible(
        forWhat: Name,
        knownLocations: Locations,
      ): Option[Coords2D] =
        if (forWhat == name) {
          knownLocations.get(from) map { found =>
            found + delta
          }
        } else if (forWhat == from) {
          knownLocations.get(name) map { found =>
            found - delta
          }
        } else {
          none
        }
    }

    final case class Between(name: Name, a: Name, b: Name) extends Instruction {
      def determineIfPossible(
        forWhat: Name,
        knownLocations: Locations,
      ): Option[Coords2D] =
        if (forWhat == name) {
          for {
            aCoords <- knownLocations.get(a)
            bCoords <- knownLocations.get(b)
            sum      = aCoords + bCoords
            _        = assert(sum.x % 2 == 0 && sum.y % 2 == 0)
          } yield Coords2D.of(sum.x / 2, sum.y / 2)
        } else if (forWhat == a) {
          for {
            bCoords   <- knownLocations.get(b)
            midCoords <- knownLocations.get(name)
            diff       = bCoords - midCoords
          } yield midCoords - diff
        } else if (forWhat == b) {
          for {
            aCoords   <- knownLocations.get(a)
            midCoords <- knownLocations.get(name)
            diff       = aCoords - midCoords
          } yield midCoords - diff
        } else {
          none
        }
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
  ): Option[Coords2D] = {
    val coords = input.flatMap { instruction =>
      instruction.determineIfPossible(name, knownLocations)
    }.toSet

    coords.toList match {
      case Nil        => none
      case one :: Nil => one.some
      case _          => s"Unexpected to have so many different coords: $coords".fail
    }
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
      println("Yet to find:")
      yetToFind.toList.sortBy(_.toString) foreach { location =>
        data.find(_.name == location) foreach { instruction =>
          println(instruction)
        }
      }
      println()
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

  // It seems there just may be too much uncertainty to solve this like this...
  def part2Failed(data: Input): Coords2D =
    solve(data, Map.empty, data.map(_.name).toSet, Name.parse("X"))

  def part2(data: Input): Coords2D = {
    implicit val optimizer: Optimizer = Optimizer.z3()
    import optimizer._

    // Note that it needs to be reals to satisfy...
    def xVar(name: Name): RealExpr = labeledReal(s"x_$name")
    def yVar(name: Name): RealExpr = labeledReal(s"y_$name")

    data foreach {
      case Instruction.At(name, coords)          =>
        addConstraints(
          xVar(name) === realConstant(coords.x),
          yVar(name) === realConstant(coords.y),
        )
      case Instruction.Offset(name, delta, from) =>
        addConstraints(
          xVar(name) === (xVar(from) + realConstant(delta.x)),
          yVar(name) === (yVar(from) + realConstant(delta.y)),
        )
      case Instruction.Between(name, a, b)       =>
        addConstraints(
          (realConstant(2) * xVar(name)) === (xVar(a) + xVar(b)),
          (realConstant(2) * yVar(name)) === (yVar(a) + yVar(b)),
        )
    }

    val target = Name.parse("X")
    runExternal(s"x_$target", s"y_$target") match {
      case Some(List(x, y)) =>
        Coords2D.of(realResultToInt(x), realResultToInt(y))
      case _                => "No solution found".fail
    }
  }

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
