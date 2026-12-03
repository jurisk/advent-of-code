package jurisk.adventofcode.y2026

import jurisk.geometry.Coords2D
import jurisk.geometry.Field2D
import jurisk.utils.FileInput._

object Advent03 {
  type Input = Field2D[Boolean]
  type N     = Int

  def parse(input: String): Input =
    Field2D.parseBooleanField(input)

  def part1(data: Input): N =
    (for {
      (topLeftCoord, topLeftValue)         <- data.allCoordsAndValues
      (bottomRightCoord, bottomRightValue) <- data.allCoordsAndValues
      xDiff                                 = bottomRightCoord.x - topLeftCoord.x
      yDiff                                 = bottomRightCoord.y - topLeftCoord.y
      if xDiff > 0
      if yDiff > 0
      if xDiff == yDiff
      topRightCoord                         = Coords2D.of(topLeftCoord.x, bottomRightCoord.y)
      bottomLeftCoord                       = Coords2D.of(bottomRightCoord.x, topLeftCoord.y)
      topRightValue                         = data.atOrElse(topRightCoord, false)
      bottomLeftValue                       = data.atOrElse(bottomLeftCoord, false)
      if topLeftValue && bottomRightValue && topRightValue && bottomLeftValue
    } yield 1).sum

  def part2(data: Input): N = {
    def countRotatedSquares(
      topLeftCoord: Coords2D,
      bottomRightCoord: Coords2D,
      size: Int,
    ): N =
      (for {
        shift <- 0 until size
        a      = Coords2D.of(topLeftCoord.x + shift, topLeftCoord.y)
        b      = Coords2D.of(bottomRightCoord.x, bottomRightCoord.y - size + shift)
        c      = Coords2D.of(bottomRightCoord.x - shift, bottomRightCoord.y)
        d      = Coords2D.of(topLeftCoord.x, bottomRightCoord.y - shift)
        if data.atOrElse(a, false) && data.atOrElse(b, false) && data.atOrElse(
          c,
          false,
        ) && data.atOrElse(d, false)
      } yield 1).sum

    (for {
      topLeftCoord     <- data.allCoords
      bottomRightCoord <- data.allCoords
      xDiff             = bottomRightCoord.x - topLeftCoord.x
      yDiff             = bottomRightCoord.y - topLeftCoord.y
      if xDiff > 0
      if yDiff > 0
      if xDiff == yDiff
    } yield countRotatedSquares(topLeftCoord, bottomRightCoord, xDiff)).sum
  }

  def parseFile(fileName: String): Input =
    parse(readFileText(fileName))

  def fileName(suffix: String): String =
    s"2026/03$suffix.txt"

  def main(args: Array[String]): Unit = {
    val realData: Input = parseFile(fileName(""))

    println(s"Part 1: ${part1(realData)}")
    println(s"Part 2: ${part2(realData)}")
  }
}
