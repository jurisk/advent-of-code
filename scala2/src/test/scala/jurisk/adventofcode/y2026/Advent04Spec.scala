package jurisk.adventofcode.y2026

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers._

import Advent04._

class Advent04Spec extends AnyFreeSpec {
  private def testData0 = parseFile(fileName("-test-00"))
  private def testData1 = parseFile(fileName("-test-01"))
  private def realData  = parseFile(fileName(""))

  "part 1" - {
    "test" in {
      part1(testData0) shouldEqual 16
    }

    "real" in {
      part1(realData) shouldEqual 7_920
    }
  }

  "part 2" - {
    "test" in {
      part2(testData1) shouldEqual 16
    }

    "real" in {
      part2(realData) shouldEqual 1_912
    }
  }
}
