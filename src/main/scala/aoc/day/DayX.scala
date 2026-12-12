package aoc.day

import DayCase.{Puzzle, Test}
import aoc.common.Input.InputString
import aoc.common.parser.Parser
import aoc.common.parser.ParserDsl.*

object DayX extends Day:
  type P1 = Int
  type P2 = Int
  type P  = Problem

  case class Problem(x: Int)

  def part1(problem: Problem): P1 =
    ???

  def part2(problem: Problem): P2 =
    ???

  val parser: Parser[Problem] = p"$int".as

  val cases: List[DayCase[P1, P2]] = List(
    Test("example", InputString.trimmed("""""")),
    Puzzle(puzzleInput)
  )
end DayX
