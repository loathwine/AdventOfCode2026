package aoc.day

import zio.*

import aoc.common.Input.InputString
import aoc.common.Util.uninterleaved
import aoc.common.parser.ImplicitParser.{*, given}
import aoc.common.parser.Parser
import aoc.common.parser.ParserDsl.*
import aoc.day.DayCase.{Puzzle, Test}
import neotype.common.PositiveInt
import scala.collection.View

object Day4 extends Day:
  type P1 = Int
  type P2 = Int
  type P  = String

  /*
  Idea: constraint solver. Imagine a target string T=abcdefgh and length n
  E.g. with len 3 for example it means we get equivalence classes
  - a = d = g
  - b = e = h
  - c = f
  if any of these classes are unsound, 3 is impossible and we go to the next n+1.
  The extremes
  - n = 1 => a = b = c = d = e = f = g = h
  - n = size(target) => a = a && b = b && ... (tautology)

  How to check if a clause is sound? Ignore ?, rest must all be the same.
   */

  case class Solver(target: String):
    def soundClass(contents: View[Char]): Option[Char] =
      val known = contents.filterNot(_ == '?')
      known.headOption.fold(Some('r'))(h => Option.when(known.forall(_ == h))(h))

    def solveWithLen(n: PositiveInt): Option[String] =
      val classes  = target.uninterleaved(n)
      val solution = classes.map(soundClass).takeWhile(_.isDefined).flatten.mkString
      Option.when(solution.length == n)(solution)

    def shortestSolution: String =
      (1 to target.length).view.flatMap(i => solveWithLen(PositiveInt.makeOrThrow(i))).head
  end Solver

  def part1(in: P): P1 =
    val cases = in.linesIterator.toList
    cases.map(Solver(_).shortestSolution.length).sum

  def part2(in: P): P2 =
    val singleCase = in.linesIterator.mkString
    Solver(singleCase).shortestSolution.length

  val parser = rest

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example",
      InputString.trimmed("""rgbrgbrgbr
                            |?rv
                            |o??v???y
                            |??bg?v??
                            |??b?????
                            |???""".stripMargin),
      16
    ),
    Test.applyP2(
      "example2",
      InputString.trimmed("""rro??
                            |?g
                            |?g???
                            |??r?????
                            |??g?
                            |??
                            |yy?v?o
                            |???v
                            |b?g??
                            |?y??v?or
                            |????r?o
                            |??
                            |?????
                            |?r??v?r""".stripMargin),
      16
    ),
    Puzzle(puzzleInput, 7893, 1995)
  )
end Day4
