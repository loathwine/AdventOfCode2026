package aoc.day

import zio.*

import aoc.common.{GraphUtil, LinearAlgebra, Util}
import aoc.common.Input.InputString
import aoc.common.Util.getFirstRepeated
import aoc.common.Vector.{Dir, Pos, Vec2d}
import aoc.common.data.Rational
import aoc.common.parser.{ImplicitParser, Parser}
import aoc.common.parser.ImplicitParser.{*, given}
import aoc.common.parser.ParserDsl.*
import aoc.day.Day7.FindAt.{Between, Exactly, Relative}
import aoc.day.DayCase.{Puzzle, Test}
import doodle.core.Color
import doodle.java2d.*
import doodle.syntax.all.*
import neotype.common.NonNegativeInt
import scala.collection.View

/*
  At first I viewed this as a graph problem, but it didn't work for part 2.

  Instead view it as two systems of equations (one for x axis, one for y axis).
  X is at 123,456 =>        X - 123 = 0             X - 456 = 0
  Y is -2,+8 from X =>      Y - X + 2 = 0           Y - X - 8 = 0
  Z is between X and Y =>   2Z - X - Y = 0          2Z - X - Y = 0

  Those can be written using all variables (left side only, same with right)
   X + 0Y + 0Z - 123 = 0
   -X + Y + 0Z +   2 = 0
   -X - Y + 2Z +   0 = 0
  Or a matrix
  [1 0 0      [X      [123
  -1 1 0    x  Y   =   -2
  -1 -1 2]     Z]      0]
  Ax = b
  x = A \ b

  Except that doesn't work because the system is not square so it is not invertible.
  But hopefully the variables we're looking for can be determined.
 */
object Day7 extends Day:
  type P1 = Pos
  type P2 = Option[Pos]
  type P  = Problem

  type Label = String
  enum FindAt:
    case Exactly(p: Pos)
    case Relative(other: Label, dir: Dir)
    case Between(a: Label, b: Label)

  case class Problem(m: List[(Label, FindAt)]):
    private def toEquation(label: Label, findAt: FindAt, axis: Vec2d => Int) = findAt match
      case FindAt.Exactly(p)           =>
        // label*1 = p
        LinearAlgebra.Equation(Map(label -> Rational.one), Rational(axis(p)))
      case FindAt.Relative(other, dir) =>
        // label*1 - other*1 = dir
        LinearAlgebra.Equation(Map(label -> Rational.one, other -> -Rational.one), Rational(axis(dir)))
      case FindAt.Between(a, b)        =>
        // 2*label - a - b = 0
        LinearAlgebra.Equation(Map(label -> Rational(2), a -> Rational(-1), b -> Rational(-1)), Rational.zero)

    private def solve(axis: Vec2d => Int) = LinearAlgebra.gaussJordan(m.map(toEquation(_, _, axis))).get
    private val solvedX                   = solve(_.x)
    private val solvedY                   = solve(_.y)

    def positionOf(label: Label): Option[Pos] =
      for
        x <- solvedX.get(label).flatMap(_.value).flatMap(_.toWhole).map(_.toInt)
        y <- solvedY.get(label).flatMap(_.value).flatMap(_.toWhole).map(_.toInt)
      yield Pos(x, y)
  end Problem

  def part1(problem: P): P1 =
    problem.positionOf("SHOVEL").get

  def part2(problem: P): P2 =
    problem.positionOf("X")

  val pos                    = p"$int,$int".as[Pos]
  val dir                    = p"$signed,$signed".as[Dir]
  val findAt: Parser[FindAt] =
    p"at $pos".as[Exactly] | p"$dir from $word".map((dir, other) => Relative(other, dir)) |
      p"between $word and $word".as[Between]
  val parser                 = p"$word is $findAt".lines.as[Problem]

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example",
      InputString.trimmed("""A is at 10606,13707
                            |B is +17,-161 from A
                            |C is -91,+60 from D
                            |E is at 10379,13888
                            |G is +0,-0 from H
                            |SHOVEL is between F and C
                            |F is at 9960,13817
                            |D is between E and B""".stripMargin),
      Pos(10185, 13797),
      None
    ),
    Puzzle(puzzleInput, Pos(11342, 15364), Some(Pos(11005, 11361)))
  )
end Day7
