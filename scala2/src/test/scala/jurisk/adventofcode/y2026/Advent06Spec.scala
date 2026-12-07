package jurisk.adventofcode.y2026

import jurisk.geometry.Coords2D
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers._

import Advent06._

class Advent06Spec extends AnyFreeSpec {
  private def testData = parseFile(fileName("-test-00"))
  private def realData = parseFile(fileName(""))

  "part 1" - {
    "test" in {
      part1(testData) shouldEqual 6
    }

    "real" in {
      part1(realData) shouldEqual 1_347
    }
  }

  "part 2" - {
    "test" in {
      val TestKnownPositions = Map(
        LightId(1) -> Coords2D.of(11, 20),
        LightId(2) -> Coords2D.of(10, 22),
        LightId(3) -> Coords2D.of(12, 20),
      )

      val TestFindPositionFor = LightId(7)

      part2(
        testData,
        TestKnownPositions,
        TestFindPositionFor,
      ) shouldEqual Coords2D.of(12, 22)
    }

    "real" ignore {
      part2(
        realData,
        RealKnownPositions,
        RealFindPositionFor,
      ) shouldEqual Coords2D.of(33, 41)
    }
  }
}
