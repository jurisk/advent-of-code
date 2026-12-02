package jurisk.adventofcode.y2026

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers._

import Advent02._

class Advent02Spec extends AnyFreeSpec {
  private def realData = parseFile(fileName(""))

  "part 1" - {
    "test" in {
      part1(parse("obbvb")) shouldEqual 16
    }

    "real" in {
      part1(realData) shouldEqual 3_544
    }
  }

  "part 2" - {
    "rybryb" in {
      part2(parse("rybryb")) shouldEqual 6 + 6 + 4 + 6 + 4 + 6
    }

    "vrvbvg" in {
      part2(parse("vrvbvg")) shouldEqual 33
    }

    "groovyyoyo" in {
      part2(parse("groovyyoyo")) shouldEqual 55
    }

    "roygbvroygbvroygbv" in {
      part2(parse("roygbvroygbvroygbv")) shouldEqual 103
    }

    "real" in {
      part2(realData) shouldEqual 5_683
    }
  }
}
