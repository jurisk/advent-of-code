package jurisk.adventofcode.y2026

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers._

import Advent08._

class Advent08Spec extends AnyFreeSpec {
  private def testData = parseFile(fileName("-test-00"))
  private def realData = parseFile(fileName(""))

  "part 1" - {
    "test" in {
      part1(testData) shouldEqual "dceacbed"
    }

    "real" in {
      part1(realData) shouldEqual "hfcwjvcpqhvwjpqh"
    }
  }

  "part 2" - {
    "test" in {
      part2(testData) shouldEqual "edebcaac"
    }

    "real" in {
      part2(realData) shouldEqual 0
    }
  }
}
