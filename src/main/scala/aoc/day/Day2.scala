package aoc.day

import zio.*

import DayCase.{Puzzle, Test}
import aoc.common.Input.InputString
import aoc.common.Util.frequency
import aoc.common.Util.posMod
import aoc.common.parser.ImplicitParser.{*, given}
import aoc.common.parser.Parser
import aoc.common.parser.ParserDsl.*
import neotype.common.PositiveInt

object Day2 extends Day:
  type P1 = Int
  type P2 = Int
  type P  = String

  case class Waypoints(pattern: String):
    private val indexOf                 = pattern.zipWithIndex.toMap
    private val size                    = pattern.size
    def dist(from: Char, to: Char): Int =
      val f   = indexOf(from)
      val t   = indexOf(to)
      // 012345|012345
      //       |6789
      val res = posMod(t - f, size)
      if res == 0 then size else res
    val allDist                         = (for
      c1 <- pattern
      c2 <- pattern
    yield (c1, c2) -> dist(c1, c2)).toMap

  def part1(in: P): P1 =
    val waypoints = Waypoints("roygbv")
    in.prepended('r').sliding(2).map(pair => pair(0) -> pair(1)).map(waypoints.allDist).sum

  def part2(in: P): P2 =
    val waypoints = Waypoints("roygbv")

    def longest(at: Char, rem: Map[Char, PositiveInt], acc: Int): Int =
      if rem.isEmpty then acc
      else
        val candidates    = rem.keys.map(c => c -> waypoints.allDist(at, c)).toList.sortBy(_._2).reverse
        val (first, dist) = candidates.head
        val count         = rem(first)

        if first == at then longest(at, rem.removed(at), acc + count * dist)
        else
          longest(
            first,
            PositiveInt.make(rem(first) - 1).toOption.fold(rem.removed(first))(rem.updated(first, _)),
            acc + dist
          )

    longest('r', in.toList.frequency, 0)

  val parser = rest

  val cases: List[DayCase[P1, P2]] = List(
    Test("example", InputString("""obbvb"""), 16),
    Test.applyP2("example2", InputString("rybryb"), 32),
    Puzzle(puzzleInput, 3714, 6097)
  )
end Day2
