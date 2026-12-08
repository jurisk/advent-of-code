package jurisk.adventofcode.y2026

import jurisk.utils.FileInput._
import jurisk.utils.Parsing.StringOps

import scala.annotation.tailrec

object Advent08 {
  final case class Input(
    seed: String,
    passwordStart: Long,
    passwordLength: Int,
  )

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

  def solve(data: Input): Result = {
    val minLength = data.passwordStart + data.passwordLength

    @tailrec
    def f(acc: String, nextStep: Int): String =
      if (acc.length >= minLength) {
        acc
      } else {
        val taken   = acc.substring(nextStep - 1, (nextStep - 1) + nextStep)
        val updated = acc + taken.reverse
        println(s"Step $nextStep")
        println(acc)
        println(updated)
        println()
        f(updated, nextStep + 1)
      }

    val extended = f(data.seed, 1)
    extended.substring((data.passwordStart - 1).toInt, (minLength - 1).toInt)
  }

  def part1(data: Input): Result = solve(data)

  def part2(data: Input): Result =
    solve(data.copy(passwordStart = data.passwordStart + 100000000000000L))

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
