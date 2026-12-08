package jurisk.adventofcode.y2026

import jurisk.math.QuadraticEquation
import jurisk.utils.FileInput._
import jurisk.utils.Parsing.StringOps

import scala.annotation.tailrec

object Advent08 {
  final case class Input(
    seed: String,
    passwordStart: Long,
    passwordLength: Int,
  ) {
    def calculatedInStep(idx: Long): Long = {
      // Lengths:
      // After Step 1: S + 1
      // After Step 2: S + 1 + 2
      // After Step 3: S + 1 + 2 + 3
      // ...
      // After Step N: S + (N * (N + 1)) / 2
      // Solve - find smallest N so that "S + (N * (N + 1)) / 2 >= idx"
      // N * N + N - ((idx - S) * 2) >= 0

      val s        = seed.length
      val solution =
        QuadraticEquation[Double](1, 1, -(idx - s).toDouble * 2).roots
      solution match {
        case Nil        => 0
        case List(_, b) => b.floor.toLong
        case _          => s"Unexpected $solution".fail
      }
    }

    def stepStart(step: Long): Long =
      seed.length + (step * (step + 1)) / 2

    def comesFrom(idx: Long): Long = {
      val step                = calculatedInStep(idx)
      val start               = stepStart(step)
      val offset              = idx - start
      val referenceStepStart  = step
      val referenceStepFinish = referenceStepStart + step
      val result              = referenceStepFinish - offset
      result
    }

    def charAt(idx: Long): Char =
      if (idx < seed.length) {
        seed(idx.toInt)
      } else {
        val cf = comesFrom(idx)
        charAt(cf)
      }
  }

  type Result = String

  def parse(input: String): Input =
    input.splitLines match {
      case List(seed, start, length) =>
        Input(
          seed.removePrefixUnsafe("Seed: "),
          start.removePrefixUnsafe("Password start: ").toInt,
          length.removePrefixUnsafe("Password length: ").toInt,
        )
      case _                         => input.failedToParse
    }

  def extendCrude(data: Input, length: Long): String = {
    @tailrec
    def f(acc: String, step: Int): String =
      if (acc.length >= length) {
        acc
      } else {
        val taken   = acc.substring(step, 2 * step + 1)
        val updated = acc + taken.reverse
        println(s"Step ${step + 1}")
        println(acc)
        println(updated)
        println()
        f(updated, step + 1)
      }

    f(data.seed, 0)
  }

  def solveCrude(data: Input): Result = {
    val minLength = data.passwordStart + data.passwordLength
    val extended  = extendCrude(data, minLength)
    extended.substring((data.passwordStart - 1).toInt, (minLength - 1).toInt)
  }

  def solveSmart(data: Input): Result =
    (for {
      idx <-
        data.passwordStart - 1 until data.passwordStart + data.passwordLength - 1
    } yield data.charAt(idx)).mkString

  def part1(data: Input): Result = solveSmart(data)

  def part2(data: Input): Result =
    solveSmart(data.copy(passwordStart = data.passwordStart + 100000000000000L))

  def parseFile(fileName: String): Input =
    parse(readFileText(fileName))

  def fileName(suffix: String): String =
    s"2026/08$suffix.txt"

  def main(args: Array[String]): Unit = {
    val realData: Input = parseFile(fileName(""))

    println(s"Part 1: ${part1(realData)}")
    println(s"Part 2: ${part2(realData)}")
  }
}
