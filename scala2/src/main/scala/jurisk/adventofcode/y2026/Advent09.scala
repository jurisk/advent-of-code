package jurisk.adventofcode.y2026

import cats.implicits.catsSyntaxOptionId
import cats.implicits.none
import jurisk.algorithms.Backtracking
import jurisk.algorithms.Backtracker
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

  // Does the square agree with every neighbour that is already known?
  private def isValidInPosition(
    field: Field2D[Square],
    c: Coords2D,
    square: Square,
  ): Boolean =
    CardinalDirections.forall { d =>
      val connects = square.connections.contains(d)
      field.at(c + d) match {
        case Some(Square.DamagedTrace)                         => true
        case Some(neighbour) if neighbour.connections.nonEmpty =>
          neighbour.connections.contains(d.invert) == connects
        case _                                                 => !connects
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

  private object LoopBacktracking {
    final case class State(field: Input, todo: List[Coords2D])
  }

  // Fills damaged squares one by one so that all non-obstruction squares end up
  // on a single closed loop. Invalid states are never created: each placement
  // must agree with the neighbours and must not close a loop that is too short.
  final private class LoopBacktracking(total: Int)
      extends Backtracking[Input, LoopBacktracking.State] {
    import LoopBacktracking.State

    // Length of the closed loop that passes through `c`, if it is closed
    @tailrec
    private def loopLength(
      field: Input,
      start: Coords2D,
      at: Coords2D,
      heading: CardinalDirection2D,
      steps: Int,
    ): Option[Int] =
      if (at == start) steps.some
      else
        field.at(at).filter(_.connections.nonEmpty) match {
          case Some(square) =>
            val out = (square.connections - heading.invert).head
            loopLength(field, start, at + out, out, steps + 1)
          case None         => none
        }

    private def closesShortLoop(
      field: Input,
      c: Coords2D,
    ): Boolean = {
      val d = field.at(c).toList.flatMap(_.connections).head
      loopLength(field, c, c + d, d, 1).exists(_ < total)
    }

    def root(field: Input): State = {
      val completed = completeWhatIsPossible(field)
      State(
        completed,
        completed.allCoordsAndValues.collect { case (c, Square.DamagedTrace) =>
          c
        }.toList,
      )
    }

    def reject(field: Input, state: State): Boolean = false

    def accept(field: Input, state: State): Boolean = state.todo.isEmpty

    def extensions(field: Input, state: State): Seq[State] =
      state.todo match {
        case c :: rest =>
          Square.DeterminedTraces
            .filter(isValidInPosition(state.field, c, _))
            .map(state.field.updatedAtUnsafe(c, _))
            .filterNot(closesShortLoop(_, c))
            .map(State(_, rest))
        case Nil       => Nil
      }
  }

  def part2(data: Input): N = {
    val total = data.entries.count { case (_, square) =>
      square != Square.Obstruction
    }

    Backtracker
      .solve(new LoopBacktracking(total))(data)
      .map(state => printTime(state.field))
      .getOrElse(0L)
  }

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
