package jurisk.adventofcode.y2026

import jurisk.geometry.Coords2D
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers._

import Advent09._

class Advent09Spec extends AnyFreeSpec {
  private def testData00 = parseFile(fileName("-test-00"))
  private def testData01 = parseFile(fileName("-test-01"))
  private def realData   = parseFile(fileName(""))

  "misc" - {
    "validSquares" in {
      validSquares(
        parse("""F.7#F7
                |L.....
                |F..JF.
                |L..7..
                |F.....
                |L.J#LJ""".stripMargin),
        Coords2D.of(1, 0),
      ) shouldEqual List(Square.HorizontalTrace)
    }
  }

  "part 1" - {
    "test 00" in {
      part1(testData00) shouldEqual 290521
    }

    "test 01" in {
      part1(testData01) shouldEqual 1853455
    }

    "real" in {
      part1(realData) shouldEqual 7900614718L
    }
  }

  "part 2" - {
    "test 00" in {
      part2(testData00) shouldEqual 662985
    }

    "test 01" in {
      part2(testData01) shouldEqual 2663193
    }

    "real" in {
      part2(realData) shouldEqual 8724107804L
    }
  }
}
