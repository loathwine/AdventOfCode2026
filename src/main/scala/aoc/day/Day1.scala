package aoc.day

import zio.*

import DayCase.{Puzzle, Test}
import aoc.common.ImplicitParser.{*, given}
import aoc.common.Input.InputString
import aoc.common.Parser

object Day1 extends Day:
  type P1 = Int
  type P2 = Int

  def part1(in: String): Task[P1] = ZIO.attempt {
    val nums     = Parser.separatedBy("\n")(Parser.parseInt(10)).unsafeParse(in)
    val countMap = nums.groupMapReduce(identity)(_ => 1)(_ + _)
    countMap.toList.map((k, v) => (key = k, count = v)).sortBy(_.count).map(_.key).reverse.take(3).product
  }

  def part2(in: String): Task[P2] = ZIO.attempt {
    val nums     = Parser.separatedBy("\n")(Parser.parseInt(10)).unsafeParse(in)
    val countMap = nums.groupMapReduce(identity)(_ => 1)(_ + _)
    countMap.toList.map((k, v) => (key = k, count = v)).sortBy(_.count).map(_.key).take(3).product
  }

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
