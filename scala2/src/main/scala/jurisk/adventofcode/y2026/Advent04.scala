package jurisk.adventofcode.y2026

import cats.implicits._
import cats.kernel.Monoid
import jurisk.utils.FileInput._
import jurisk.utils.Parsing.StringOps

import scala.annotation.tailrec

object Advent04 {
  sealed trait Color

  private object Color {
    private case object Red    extends Color
    private case object Orange extends Color
    private case object Yellow extends Color
    private case object Green  extends Color
    private case object Blue   extends Color
    private case object Violet extends Color

    def parse(ch: Char): Color =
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

  final case class Barcode(colors: List[Option[Color]]) {
    private def canPrintIn(n: N): Boolean =
      colors
        .grouped(n)
        .map { x =>
          x.padTo(n, none)
        }
        .toList
        .transpose
        .map {
          _.toSet.flatten
        }
        .forall(_.size <= 1)

    def fewestInstructionsToPrint: N = {
      @tailrec
      def f(current: N): N =
        if (current >= colors.length) {
          colors.length
        } else {
          if (canPrintIn(current)) {
            current
          } else {
            f(current + 1)
          }
        }

      f(1)
    }
  }

  private object Barcode {
    implicit val monoid: Monoid[Barcode] = new Monoid[Barcode] {
      def empty: Barcode = Barcode(Nil)

      def combine(a: Barcode, b: Barcode): Barcode =
        Barcode(a.colors ++ b.colors)
    }

    def parse(s: String): Barcode = {
      val colors = s.toList.map {
        case '?' => none
        case ch  => Color.parse(ch).some
      }
      Barcode(colors)
    }
  }

  type Input = List[Barcode]
  type N     = Int

  def parse(input: String): Input =
    input.parseLines(Barcode.parse)

  def part1(data: Input): N =
    data.map(_.fewestInstructionsToPrint).sum

  def part2(data: Input): N =
    data.combineAll.fewestInstructionsToPrint

  def parseFile(fileName: String): Input =
    parse(readFileText(fileName))

  def fileName(suffix: String): String =
    s"2026/04$suffix.txt"

  def main(args: Array[String]): Unit = {
    val realData: Input = parseFile(fileName(""))

    println(s"Part 1: ${part1(realData)}")
    println(s"Part 2: ${part2(realData)}")
  }
}
