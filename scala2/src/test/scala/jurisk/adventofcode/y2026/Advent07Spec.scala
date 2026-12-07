package jurisk.adventofcode.y2026

import jurisk.geometry.Coords2D
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers._

import Advent07._

class Advent07Spec extends AnyFreeSpec {
  private def testData = parseFile(fileName("-test-00"))
  private def realData = parseFile(fileName(""))

  "part 1" - {
    "test" in {
      part1(testData) shouldEqual Coords2D(10185, 13797)
    }

    "real" in {
      part1(realData) shouldEqual Coords2D(19959, 11185)
    }
  }

  "part 2" - {
    "real" in {
      part2(realData) shouldEqual Coords2D.of(17537, 13787)
    }
  }
}
