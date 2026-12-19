package aoc.day

import zio.*

import aoc.common.Input.InputString
import aoc.common.parser.{ImplicitParser, Parser}
import aoc.common.parser.ImplicitParser.{*, given}
import aoc.day.Day11.Cond.{GreaterThan, LessThan}
import aoc.day.DayCase.{Puzzle, Test}
import neotype.common.PositiveLong

object Day11 extends Day:
  type P1 = Long
  type P2 = Long
  type P  = Program

  enum Cond:
    case GreaterThan(n: Long)
    case LessThan(n: Long)
    def evaluate(acc: Long): Boolean = this match
      case Cond.GreaterThan(n) => acc > n
      case Cond.LessThan(n)    => acc < n
    def inverse: Cond                = this match
      case Cond.GreaterThan(n) => Cond.LessThan(n + 1)
      case Cond.LessThan(n)    => Cond.GreaterThan(n - 1)

  case class Update(accSign: Int, c: Long, cond: Option[Cond])

  object Update:
    val eatAcc      = Parser.eatString("acc")
    val parseSign   = Parser.charMap('-' -> -1, '+' -> 1)
    val parseCond   = Parser.oneOf(
      Parser.eatString("> ") *> Parser.parseLong(10).map(Cond.GreaterThan.apply),
      Parser.eatString("< ") *> Parser.parseLong(10).map(Cond.LessThan.apply),
    )
    val parseUpdate = for
      _            <- Parser.eatString("acc = ")
      (c, accSign) <- Parser.oneOf(
                        for
                          c    <- Parser.parseLong(10) <* " "
                          sign <- parseSign <* " "
                          _    <- eatAcc
                        yield (c, sign),
                        for
                          _    <- eatAcc <* " "
                          sign <- parseSign <* " "
                          c    <- Parser.parseLong(10)
                        yield (c * sign, 1)
                      )
      cond         <- (Parser.eatString(" if acc ") *> parseCond).option
    yield Update(accSign, c, cond)
  end Update

  // Inclusive [from, to]
  case class Range(from: Long, to: Long):
    def map(f: Long => Long): Range       =
      val a = f(from)
      val b = f(to)
      Range(a.min(b), a.max(b))
    def filter(cond: Cond): Option[Range] =
      val res = cond match
        case Cond.GreaterThan(n) =>
          Range(from.max(n + 1), to)
        case Cond.LessThan(n)    =>
          Range(from, to.min(n - 1))
      Option.when(res.from <= res.to)(res)
    def size: Long                        = to - from + 1

  case class Ranges private (nonOverlapping: List[Range]):
    def map(f: Long => Long): Ranges = Ranges.make(nonOverlapping.map(_.map(f)))
    def filter(cond: Cond): Ranges   = Ranges.make(nonOverlapping.flatMap(_.filter(cond)))
    def union(other: Ranges): Ranges = Ranges.make(nonOverlapping ++ other.nonOverlapping)
    def size: Long                   = nonOverlapping.map(_.size).sum

    override def toString: String = nonOverlapping.map(r => s"[${r.from}, ${r.to}]").mkString(", ")
  object Ranges:
    def make(ranges: List[Range]): Ranges =
      ranges.sortBy(x => x.from -> x.to) match
        case Nil          => Ranges(Nil)
        case head :: tail =>
          val res = tail.foldLeft(head -> List.empty[Range]) { case ((curr, acc), r) =>
            if r.from > curr.to + 1 then (r, curr :: acc)
            else Range(curr.from, curr.to.max(r.to)) -> acc
          }
          Ranges((res._1 :: res._2).reverse)

  case class Program(updates: List[Update]):
    def run(start: Long): Long =
      updates.foldLeft(start)((acc, update) =>
        if update.cond.exists(!_.evaluate(acc)) then acc
        else acc * update.accSign + update.c
      )

    /*
      1. acc = acc + 1 if acc < 3633
      2. acc = 6574 - acc
      3. acc = acc + -554

      3. [[2026, 2026]] = acc + -554 // Add 554 to all ranges
      2. [[2580, 2580]] = 6574 - acc // 6574 - acc = 2580, 2580 - 6574 = -acc, -(2580 - 6574) = acc
      1. [[3994,3994]] = acc + 1 if acc < 3633 // 3994 = acc + 1 if acc < 3633, acc = 3993 NOT < 3633, [3994]
     */
    def unwind(after: Ranges, update: Update): Ranges =
      val before = after.map(i => (i - update.c) * update.accSign)
      update.cond match
        case Some(cond) => before.filter(cond).union(after.filter(cond.inverse))
        case None       => before

    def inverse(target: Long): Long =
      updates.reverse.foldLeft(Ranges.make(List(Range(target, target))))(unwind).size
  end Program

  object Program:
    val parse = Update.parseUpdate.lines.map(Program.apply)

  // What output do we get if input is 2026?
  // I initially just solved it by copying the code and running it :P
  def part1(program: P): P1 =
    program.run(2026)

  // Which inputs result in 2026?
  def part2(program: P): P2 =
    program.inverse(2026)

  val parser = Program.parse

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example",
      InputString.trimmed("""acc = acc + 48 if acc < 460
                            |acc = 1538 - acc
                            |acc = 2109 - acc if acc > 1055
                            |acc = acc + 513
                            |acc = acc + -8 if acc > 1554
                            |acc = 3937 - acc
                            |acc = 4773 - acc if acc > 2385
                            |acc = acc + 1 if acc > 2380
                            |acc = 4765 - acc if acc < 2382
                            |acc = acc + -1 if acc < 2384
                            |acc = 4769 - acc if acc < 2385
                            |acc = acc + -359""".stripMargin),
      3545L,
      40L
    ),
    Puzzle(puzzleInput, 49492139L, 190619905590320L)
  )
end Day11
