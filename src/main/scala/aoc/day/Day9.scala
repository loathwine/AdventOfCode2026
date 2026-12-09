package aoc.day

import zio.*

import aoc.common.ImplicitParser.{*, given}
import aoc.common.Input.InputString
import aoc.common.Parser
import aoc.day.DayCase.{Puzzle, Test}

object Day9 extends Day:
  type P1 = Int
  type P2 = Int

  /*
  | takes 2 microseconds to print.
  - takes 3 microseconds to print.
  F takes 5 microseconds to print.
  7 takes 7 microseconds to print.
  L takes 11 microseconds to print.
  J takes 13 microseconds to print.
   */

  def part1(in: String): Task[P1] = ZIO.attempt {
    ???
  }

  def part2(in: String): Task[P2] = ZIO.attempt {
    ???
  }

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example",
      InputString.trimmed("""...#..
                            |......
                            |F...F.
                            |L..7..
                            |......
                            |...#..""".stripMargin),
      290521
    ),
    Test(
      "tiny",
      InputString.trimmed("""F-7
                          ||#|
                          |L-J""".stripMargin),
      50104
    ),
    Test(
      "large",
      InputString.trimmed("""..........
                            |.|.F..|...
                            |..|....-..
                            |...L.F-..J
                            |L...#...-.
                            |.....-...|
                            |..7#L..|..
                            ||.........
                            |..||..-.-.
                            |..........""".stripMargin),
      1853455
    ),
    Puzzle(puzzleInput)
  )
end Day9
