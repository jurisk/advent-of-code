package jurisk.adventofcode.y2026

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers._

import Advent03._

class Advent03Spec extends AnyFreeSpec {
  private def testData = parseFile(fileName("-test-00"))
  private def realData = parseFile(fileName(""))

  "part 1" - {
    "test 1" in {
      part1(parse("""#...#
                    |.....
                    |.....
                    |.....
                    |#...#""".stripMargin)) shouldEqual 1

      part1(parse(""".#..#
                    |.....
                    |.....
                    |.#..#
                    |.....""".stripMargin)) shouldEqual 1
    }

    "test 5" in {
      part1(parse("""#.#.#
                    |.....
                    |#.#.#
                    |.....
                    |#.#.#""".stripMargin)) shouldEqual 5
    }

    "test 30" in {
      part1(parse("""#####
                    |#####
                    |#####
                    |#####
                    |#####""".stripMargin)) shouldEqual 30
    }

    "real" ignore {
      part1(realData) shouldEqual 279
    }
  }

  "part 2" - {
    "test 1 a" in {
      part2(parse("""#...#
                    |.....
                    |.....
                    |.....
                    |#...#""".stripMargin)) shouldEqual 1
    }

    "test 1 b" in {
      part2(parse(""".#...
                    |....#
                    |.....
                    |#....
                    |...#.""".stripMargin)) shouldEqual 1
    }

    "test 1 c" in {
      part2(parse("""..#..
                    |.....
                    |#...#
                    |.....
                    |..#..""".stripMargin)) shouldEqual 1
    }

    "test 1 d" in {
      part2(parse("""....#..
                    |.......
                    |#......
                    |.......
                    |......#
                    |.......
                    |..#....""".stripMargin)) shouldEqual 1
    }

    "test 196" in {
      part2(parse("""#######
                    |#######
                    |#######
                    |#######
                    |#######
                    |#######
                    |#######""".stripMargin)) shouldEqual 196
    }

    "real" ignore {
      part2(realData) shouldEqual 1110
    }
  }
}
