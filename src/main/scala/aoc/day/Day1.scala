package aoc.day

import zio.*

import DayCase.{Puzzle, Test}
import aoc.common.Input.InputString
import aoc.common.Util.frequency
import aoc.common.parser.ImplicitParser.{*, given}
import aoc.common.parser.Parser
import aoc.common.parser.ParserDsl.*

object Day1 extends Day:
  type P1 = Int
  type P2 = Int
  type P  = List[Int]

  def part1(nums: P): P1 =
    nums.frequency.toList.map((k, v) => (key = k, count = v)).sortBy(_.count: Int).map(_.key).reverse.take(3).product

  def part2(nums: P): P2 =
    nums.frequency.toList.map((k, v) => (key = k, count = v)).sortBy(_.count: Int).map(_.key).take(3).product

  val parser = int.lines

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example",
      InputString("""57
                    |57
                    |55
                    |57
                    |76
                    |78
                    |57
                    |45
                    |43
                    |78
                    |43
                    |76
                    |43
                    |78
                    |57
                    |45
                    |57
                    |76
                    |43
                    |43
                    |76""".stripMargin),
      186276,
      193050
    ),
    Puzzle(puzzleInput, 281965740, 143638748)
  )
end Day1
