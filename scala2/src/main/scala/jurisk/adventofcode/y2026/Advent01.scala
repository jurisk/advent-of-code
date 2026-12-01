package jurisk.adventofcode.y2026

import jurisk.utils.CollectionOps.IterableOps
import jurisk.utils.FileInput._
import jurisk.utils.Parsing.StringOps

object Advent01 {
  type Input = List[N]
  type N     = Int

  def parse(input: String): Input =
    input.parseLines(_.toInt)

  private def calculate(data: Input, signum: Int): Int =
    data.counts.toSeq
      .sortBy { case (k, v) => (signum * v, k) }
      .take(3)
      .map { case (k, _) => k }
      .product

  def part1(data: Input): N =
    calculate(data, -1)

  def part2(data: Input): N =
    calculate(data, 1)

  def parseFile(fileName: String): Input =
    parse(readFileText(fileName))

  def fileName(suffix: String): String =
    s"2026/01$suffix.txt"

  def main(args: Array[String]): Unit = {
    val realData: Input = parseFile(fileName(""))

    println(s"Part 1: ${part1(realData)}")
    println(s"Part 2: ${part2(realData)}")
  }
}
