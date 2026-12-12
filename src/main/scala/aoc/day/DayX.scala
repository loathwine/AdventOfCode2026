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

  def part1(problem: P): P1 =
    ???

  def part2(problem: P): P2 =
    ???

  val parser = p"$int".as[Problem]

  val cases: List[DayCase[P1, P2]] = List(
    Test("example", InputString.trimmed("""""")),
    Puzzle(puzzleInput)
  )
end DayX
