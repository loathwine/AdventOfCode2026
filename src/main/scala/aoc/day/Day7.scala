package aoc.day

import zio.*

import aoc.common.{GraphUtil, ImplicitParser, Parser, Util}
import aoc.common.ImplicitParser.{*, given}
import aoc.common.Input.InputString
import aoc.common.Util.getFirstRepeated
import aoc.common.Vector.{Dir, Pos}
import aoc.day.Day7.FindAt.{Between, Exactly, Relative}
import aoc.day.DayCase.{Puzzle, Test}
import doodle.core.Color
import doodle.java2d.*
import doodle.syntax.all.*
import neotype.common.NonNegativeInt
import scala.collection.View

object Day7 extends Day:
  type P1 = Pos
  type P2 = Pos

  type Label = String
  enum FindAt:
    case Exactly(p: Pos)
    case Relative(other: Label, dir: Dir)
    case Between(a: Label, b: Label)
    case Pointed(tip: Label, tail: Label)

  case class Problem(m: Map[Label, FindAt]):
    val facts = LazyList
      .iterate(m.toSet) { known =>
        known.flatMap((l, findAt) =>
          Set(l -> findAt) ++ (findAt match
            case FindAt.Exactly(p)           => Set.empty
            case FindAt.Relative(other, dir) => Set(other -> FindAt.Relative(l, -dir))
            case FindAt.Between(a, b)        => Set(a -> FindAt.Pointed(l, b), b -> FindAt.Pointed(l, a))
            case FindAt.Pointed(tip, tail)   => Set(tip -> FindAt.Between(l, tail), tail -> FindAt.Pointed(tip, l)))
        )

      }
      .getFirstRepeated

    val factsMap = facts
      .groupMap(_._1)(_._2)

    

    var memo: Map[Label, Option[Pos]] = Map.empty

    def positionOf(label: Label): Option[Pos] =
      if memo.contains(label) then memo(label)
      else
        val pos = m.get(label) match
          case None                              => None
          case Some(FindAt.Exactly(p))           => Some(p)
          case Some(FindAt.Relative(other, dir)) => positionOf(other).map(_ + dir)
          case Some(FindAt.Between(a, b))        =>
            for
              aPos <- positionOf(a)
              bPos <- positionOf(b)
            yield Pos(aPos.x + (bPos.x - aPos.x) / 2, aPos.y + (bPos.y - aPos.y) / 2)
        memo = memo.updated(label, pos)
        pos
  end Problem

  object Problem:
    import Parser.*
    val parseLabel: Parser[Label]     = Parser.parseWord
    val parseSignedInt: Parser[Int]   =
      (eatString("+") *> ImplicitParser[NonNegativeInt]).orElse(
        eatString("-") *> ImplicitParser[NonNegativeInt].map(-_)
      )
    val findAtParser: Parser[FindAt]  = Parser.oneOf(
      for
        _ <- eatString("at ")
        x <- parseInt(10) <* ","
        y <- parseInt(10)
      yield Exactly(Pos(x, y)),
      for
        x     <- parseSignedInt <* ","
        y     <- parseSignedInt <* " from "
        other <- parseLabel
      yield Relative(other, Dir(x, y)),
      for
        _ <- eatString("between ")
        a <- parseLabel <* " and "
        b <- parseLabel
      yield Between(a, b)
    )
    val parseProblem: Parser[Problem] = Parser
      .separatedBy("\n")(for
        label  <- parseLabel
        _      <- eatString(" is ")
        findAt <- findAtParser
      yield label -> findAt)
      .map(_.toMap)
      .map(Problem.apply)
  end Problem

  def part1(in: String): Task[P1] = ZIO.attempt {
    val problem = Problem.parseProblem.unsafeParse(in)
    problem.positionOf("SHOVEL").get
  }

  def part2(in: String): Task[P2] = ZIO.attempt {
    val problem = Problem.parseProblem.unsafeParse(in)
    val m       = problem.m.keySet.map(l => problem.positionOf(l) -> l).toMap.collect { case (Some(p), l) =>
      p -> l
    }

    ???
  }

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
      Pos(10185, 13797)
    ),
    Puzzle(puzzleInput, Pos(11342, 15364))
  )
end Day7
