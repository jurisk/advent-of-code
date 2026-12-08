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
      part2(realData) shouldEqual "cwjppcvhfcwjhqhf"
    }
  }

  "misc" - {
    "calculatedInStep" in
      List(0, 0, 0, 0, 0, 1, 2, 2, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5,
        5).zipWithIndex.foreach { case (n, idx) =>
        testData.calculatedInStep(idx) shouldEqual n
      }

    "comesFrom" in
      List(
        5  -> 0,
        6  -> 2,
        7  -> 1,
        8  -> 4,
        9  -> 3,
        10 -> 2,
        11 -> 6,
        12 -> 5,
        13 -> 4,
        14 -> 3,
        15 -> 8,
        16 -> 7,
        17 -> 6,
        18 -> 5,
        19 -> 4,
      ).foreach { case (n, cf) =>
        testData.comesFrom(n) shouldEqual cf
      }
  }
}
