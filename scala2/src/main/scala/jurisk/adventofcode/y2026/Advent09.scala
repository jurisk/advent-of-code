package jurisk.adventofcode.y2026

import cats.implicits.catsSyntaxOptionId
import cats.implicits.none
import jurisk.collections.immutable.BiMap
import jurisk.collections.immutable.BiMap.BiDirectionalArrowAssociation
import jurisk.geometry.Coords2D
import jurisk.geometry.Direction2D.CardinalDirection2D
import jurisk.geometry.Direction2D.CardinalDirections
import jurisk.geometry.Direction2D.E
import jurisk.geometry.Direction2D.N
import jurisk.geometry.Direction2D.S
import jurisk.geometry.Direction2D.W
import jurisk.geometry.Field2D
import jurisk.utils.FileInput._

import scala.annotation.tailrec

object Advent09 {
  type Input = Field2D[Square]
  type N     = Long

  sealed abstract class Square(
    val char: Char,
    val basePrintTime: N,
    val connections: Set[CardinalDirection2D],
  ) extends Product
      with Serializable

  object Square {
    case object Obstruction     extends Square('#', 0, Set.empty)
    case object DamagedTrace    extends Square('.', 0, Set.empty)
    case object VerticalTrace   extends Square('|', 2, Set(N, S))
    case object HorizontalTrace extends Square('-', 3, Set(E, W))
    case object CornerF         extends Square('F', 5, Set(E, S))
    case object Corner7         extends Square('7', 7, Set(S, W))
    case object CornerL         extends Square('L', 11, Set(N, E))
    case object CornerJ         extends Square('J', 13, Set(N, W))

    val DeterminedTraces: List[Square] = List(
      VerticalTrace,
      HorizontalTrace,
      CornerF,
      Corner7,
      CornerL,
      CornerJ,
    )

    val All: List[Square] = List(
      Obstruction,
      DamagedTrace,
    ) ++ DeterminedTraces
  }

  def parse(input: String): Input = {
    val mapping: BiMap[Char, Square] =
      BiMap.from(Square.All.map(square => square.char <-> square))

    Field2D.parseFromBiMap(input, mapping)
  }

  private def isValidInPosition(
    field: Field2D[Square],
    c: Coords2D,
    square: Square,
  ): Boolean = {
    val definiteNeighbouringConnections = CardinalDirections.flatMap { d =>
      field.at(c + d).flatMap { neighbourValue =>
        if (neighbourValue == Square.DamagedTrace) {
          none
        } else {
          if (neighbourValue.connections.contains(d.invert)) {
            d.some
          } else {
            none
          }
        }
      }
    }.toSet

    val damagedNeighbours = square.connections.filter { d =>
      field.at(c + d).contains(Square.DamagedTrace)
    }

    if (definiteNeighbouringConnections == square.connections) {
      true
    } else {
      if (definiteNeighbouringConnections.size + damagedNeighbours.size == 2) {
        definiteNeighbouringConnections ++ damagedNeighbours == square.connections
      } else {
        false
      }
    }
  }

  def validSquares(field: Field2D[Square], c: Coords2D): List[Square] =
    Square.DeterminedTraces.filter(t => isValidInPosition(field, c, t))

  private def deduceSquare(
    field: Field2D[Square],
    c: Coords2D,
  ): Option[Square] =
    validSquares(field, c) match {
      case List(one) => one.some
      case _         => none
    }

  @tailrec
  private def completeWhatIsPossible(
    field: Field2D[Square]
  ): Field2D[Square] = {
//    Field2D.printCharField(field.map(_.char))

    val (newField, updatesMade) =
      field.allCoordsAndValues.foldLeft((field, 0)) {
        case ((current, countSoFar), (c, v)) =>
          if (v == Square.DamagedTrace) {
            deduceSquare(field, c) match {
              case None         =>
                (current, countSoFar)
              case Some(square) =>
                (current.updatedAtUnsafe(c, square), countSoFar + 1)
            }
          } else {
            (current, countSoFar)
          }
      }

//    println(s"Updates made: $updatesMade")

    if (updatesMade == 0) {
      newField
    } else {
      completeWhatIsPossible(newField)
    }
  }

  private def printTime(field: Field2D[Square]): N =
    field.entries.map { case (coords, square) =>
      val positionFactor: N = 1L + coords.y + 1000L * coords.x
      square.basePrintTime * positionFactor
    }.sum

  def part1(data: Input): N = {
    val completed = completeWhatIsPossible(data)
    printTime(completed)
  }

  def part2(data: Input): N =
    0

  def parseFile(fileName: String): Input =
    parse(readFileText(fileName))

  def fileName(suffix: String): String =
    s"2026/09$suffix.txt"

  def main(args: Array[String]): Unit = {
    val realData: Input = parseFile(fileName(""))

    println(s"Part 1: ${part1(realData)}")
    println(s"Part 2: ${part2(realData)}")
  }
}
