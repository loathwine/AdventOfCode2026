package aoc.day

import zio.*

import aoc.common.ImplicitParser.{*, given}
import aoc.common.Input.InputString
import aoc.common.Parser
import aoc.common.Util.uninterleaved
import aoc.day.DayCase.{Puzzle, Test}
import neotype.common.PositiveInt

object Day4 extends Day:
  type P1 = Int
  type P2 = Int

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
    def soundClass(contents: List[Char]): Option[Char] =
      val diffChars = contents.filterNot(_ == '?').toSet
      Option.when(diffChars.size <= 1)(diffChars.headOption.getOrElse('r'))

    def solveWithLen(n: PositiveInt): Option[String] =
      val classes  = target.toList.uninterleaved(n)
      val solution = classes.map(soundClass)
      Option.when(solution.forall(_.isDefined))(solution.flatten.mkString)

    def shortestSolution: String =
      val shortest = LazyList
        .range(1, target.length + 1)
        .map(i => solveWithLen(PositiveInt.makeOrThrow(i)))
        .collectFirst { case Some(res) => res }
      shortest.get
  end Solver

  def part1(in: String): Task[P1] = ZIO.attempt {
    val cases = in.linesIterator.toList
    cases.map(Solver(_).shortestSolution.length).sum
  }

  def part2(in: String): Task[P2] = ZIO.attempt {
    val singleCase = in.linesIterator.mkString
    Solver(singleCase).shortestSolution.length
  }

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
