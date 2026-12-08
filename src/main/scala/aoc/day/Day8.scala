package aoc.day

import zio.*

import aoc.common.{ImplicitParser, Parser}
import aoc.common.Input.InputString
import aoc.day.DayCase.{Puzzle, Test}

object Day8 extends Day:
  type P1 = String
  type P2 = String

  case class Problem(seed: String, passwordStart: Int, passwordLen: Int):
    def letter(i: Long): Char =
      if i < 1 then throw new IllegalArgumentException(s"ah! i is $i")
      else if i <= seed.length then seed(i.toInt - 1)
      else
        // exclude seed
        val x       = i - seed.length
        // want to determine which step I'm on
        // password grows as an arithmetic series 1 + 2 + 3 + 4 ... = n(n+1)/2
        // so I want to find max n such that n(n+1)/2 is less than x
        // n(n+1)/2 <= x - 1
        // n(n+1) <= 2x - 2
        // n*n + n - 2x - 2 <= 0
        // quadratic formula gives
        // n <= (-1 +- sqrt(1 + 4(2x - 2)))/2
        // n <= (-1 +- sqrt(1 + 8x - 8))/2
        // n <= (-1 +- sqrt(1 + 8x - 8))/2
        // n <= (-1 +- sqrt(8x - 7))/2
        // we can throw away the lower bound because it will be negative for all n > 1
        // positive root n <= (sqrt(8x - 7) - 1) / 2
        // round down to get integer solution
        val n       = ((BigInt(BigInt(8 * x - 7).bigInteger.sqrt()) - 1) / 2).toLong
        // so we are on step n + 1
        val step    = n + 1
        // and which char in that step?
        val substep = x - n * (n + 1) / 2
        // if substep = 1, then we take the last char (since reverse) i.e. letter(step + stepSize - 1) = letter(2*step - 1)
        // if substep = 2, then we take the second last char (since reverse) i.e. letter(2*step - 2)
        // => we take letter(2*step-substep)
        letter(2 * step - substep)

    def slice(start: Long, end: Long): String =
      (start to end).map(letter).mkString
  end Problem

  object Problem:
    import Parser.*
    given Parser[Problem] = for
      seed          <- eatString("Seed: ") *> parseWord <* "\n"
      passwordStart <- eatString("Password start: ") *> parseInt(10) <* "\n"
      passwordLen   <- eatString("Password length: ") *> parseInt(10)
    yield Problem(seed, passwordStart, passwordLen)

  def part1(in: String): Task[P1] = ZIO.attempt {
    val problem = ImplicitParser[Problem].unsafeParse(in)
    val res     = LazyList
      .iterate(problem.seed -> 1)((passwd, n) => (passwd + passwd.slice(n - 1, 2 * n - 1).reverse, n + 1))
      .map(_._1)
      .collectFirst {
        case passwd if passwd.length > problem.passwordStart - 1 + problem.passwordLen =>
          passwd.slice(problem.passwordStart - 1, problem.passwordStart - 1 + problem.passwordLen)
      }
    res.get
  }

  def part2(in: String): Task[P2] = ZIO.attempt {
    val problem = ImplicitParser[Problem].unsafeParse(in)
    val start   = 100000000000000L + problem.passwordStart
    problem.slice(start, start + problem.passwordLen - 1)
  }

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example",
      InputString.trimmed("""Seed: abcde
                            |Password start: 60
                            |Password length: 8""".stripMargin),
      "dceacbed",
      "edebcaac"
    ),
    Puzzle(puzzleInput, "mhsvkpmhfdvksdpm", "vkpmshfdvkppdshf")
  )
end Day8
