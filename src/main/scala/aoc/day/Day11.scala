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

  case class Range(from: Long, to: Long)
  case class Ranges(nonOverlapping: List[Range])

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
    def unwind(before: Ranges, upt: Update): Ranges =
      upt.cond match
        case Some(cond) =>
          cond match
            case Cond.GreaterThan(n) => ???
            case Cond.LessThan(n)    => ???
        case None       =>
          upt.accSign match
            case -1 => ???
            case 1  => ???

    // Idea: I think we need to keep track of ranges and maybe do dynamic programming because we could
    def inverse(target: Long): Long =

      updates.reverse.foldLeft(target)((t, update) =>
        update match
          // prevAcc * accSign + c = t =>
          // prevAcc               = (t - c)/accSign
          case Update(accSign, c, None) => (t - c) / accSign

          // prevAcc * accSign + c if prevAcc > n
          // we branch, either prevAcc > n or not
          // 1. prevAcc > n
          // 2. prevAcc <= n
          case Update(accSign, c, Some(GreaterThan(n))) =>
            ???
          case _                                        => ???
      )
  end Program

  /*
  acc = 4105 - acc
  2124 - 4 = acc if acc < 2123 // 2120, or acc >= 2123 and target = 2124
  1539 + 585 = acc // 2124
  3894 - 2355 = acc // 1539

  (2355 only valid branch)

  4709 - 2354 = 2355 if acc > 2354   4709 - 2355 = acc if acc > 2354 // 2354 - invalid, so only 2355 branch valid
  3082 - 728 = acc // 2354          3081 - 728 = acc // 2355
  6192 - 3110 = acc // 3082         6192 - 3111 = acc // 3081
  3632 - 522 = acc // 3110          3633 - 522 = acc // 3111
  3633 - 1 = acc if acc < 3633 // 3632
  6574 - 2941 = acc // 3633
  2387 + 554 = acc // 2941
  4413 - 2026 = acc // 2387
   */

  object Program:
    val parse = Update.parseUpdate.lines.map(Program.apply)

    def solutions(updates: List[Update], target: Long): Long = updates match
      case Nil          => 1
      case head :: tail =>
        head match
          // prevAcc * accSign + c = t =>
          // prevAcc               = (t - c)/accSign
          case Update(accSign, c, None)                 => solutions(tail, (target - c) / accSign)
          case Update(accSign, c, Some(GreaterThan(n))) =>
            // prevAcc * accSign + c if prevAcc > n
            // we branch, either prevAcc > n or not
            // 1. prevAcc > n
            // 2. prevAcc <= n, then we just skip the operation as it is noop
            val prevAcc = (target - c) / accSign
            ???
          case Update(accSign, c, Some(LessThan(n)))    => ???

  // What output do we get if input is 2026?
  // I actually just solved it by copying the code and running it :P
  def part1(program: P): P1 =
    program.run(2026)

  // Which inputs result in 2026?
  def part2(program: P): P2 =
    program.run(415)

  /*
    acc = acc + 48 if acc < 460
    acc = 1538 - acc
    acc = 2109 - acc if acc > 1055
    acc = acc + 513
    acc = acc + -8 if acc > 1554
    acc = 3937 - acc
    acc = 4773 - acc if acc > 2385
    acc = acc + 1 if acc > 2380
    acc = 4765 - acc if acc < 2382
    acc = acc + -1 if acc < 2384
    4769 - 2385 = acc (if acc < 2385) // 2384 if acc < 2385, or 2385
    2026 + 359 = acc // 2385
   */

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
    Puzzle(puzzleInput, 49492139L)
  )
end Day11
