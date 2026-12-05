package jurisk.adventofcode.y2026

import cats.implicits._
import jurisk.algorithms.pathfinding.Bfs
import jurisk.utils.FileInput._
import jurisk.utils.Parsing.StringOps

object Advent05 {
  type Input = List[Button]
  type N     = Int

  private val MaxDisplayed: N = 9999

  sealed trait Button extends Product with Serializable {
    protected def compute(value: N): N

    final def press(value: N): N = {
      val result = compute(value)
      if (result > MaxDisplayed) value else result
    }
  }

  object Button {
    def evaluatePresses(start: N, presses: List[Button]): N =
      presses.foldLeft(start) { case (value, button) =>
        button.press(value)
      }

    final case class Append(a: N) extends Button {
      protected def compute(value: N): N =
        if (value == 0) a else s"$value$a".toInt
    }

    final case class Multiply(a: N) extends Button {
      protected def compute(value: N): N = value * a
    }

    final case class Divide(a: N) extends Button {
      protected def compute(value: N): N = value / a
    }

    final case class Replace(a: N, b: N) extends Button {
      protected def compute(value: N): N =
        value.toString.replace(a.toString, b.toString).toInt
    }

    case object Oct extends Button {
      protected def compute(value: N): N = Integer.toOctalString(value).toInt
    }

    case object Backspace extends Button {
      protected def compute(value: N): N = value / 10
    }

    def parse(s: String): Button =
      s match {
        case "[oct]"                                      => Oct
        case "[bksp]"                                     => Backspace
        case s"[*$a]"                                     => Multiply(a.toInt)
        case s"[/$a]"                                     => Divide(a.toInt)
        case s"[$a->$b]"                                  => Replace(a.toInt, b.toInt)
        case s"[$a]" if a.nonEmpty && a.forall(_.isDigit) => Append(a.toInt)
        case _                                            => s.failedToParse
      }
  }

  def parse(input: String): Input =
    input.trim.parseList(' ', Button.parse)

  private def pressSequences(
    buttons: List[Button],
    n: Int,
  ): List[List[Button]] =
    List.fill(n)(buttons).sequence

  def part1(data: Input): N =
    (0 to 3)
      .flatMap(pressSequences(data, _))
      .map { presses =>
        Button.evaluatePresses(0, presses)
      }
      .toSet
      .sum

  def part2(data: Input): N =
    Bfs
      .bfsReachable[N](0, value => data.map(_.press(value)))
      .toSet
      .sum

  def parseFile(fileName: String): Input =
    parse(readFileText(fileName))

  def fileName(suffix: String): String =
    s"2026/05$suffix.txt"

  def main(args: Array[String]): Unit = {
    val realData: Input = parseFile(fileName(""))

    println(s"Part 1: ${part1(realData)}")
    println(s"Part 2: ${part2(realData)}")
  }
}
