package aoc.day

import aoc.common.Input.InputString
import aoc.common.parser.ParserDsl.*
import aoc.day.DayCase.{Puzzle, Test}

object Day11 extends Day:
  type P1 = Long
  type P2 = Long
  type P  = List[Update]

  enum Cond:
    case GreaterThan(n: Long)
    case LessThan(n: Long)
    def holds(acc: Long): Boolean = this match
      case GreaterThan(n) => acc > n
      case LessThan(n)    => acc < n
    def negate: Cond              = this match
      case GreaterThan(n) => LessThan(n + 1)
      case LessThan(n)    => GreaterThan(n - 1)

  // acc = sign * acc + c, if cond holds.
  case class Update(sign: Int, c: Long, cond: Option[Cond]):
    def apply(acc: Long): Long = if cond.forall(_.holds(acc)) then sign * acc + c else acc
    def undo(acc: Long): Long  = (acc - c) * sign

    def unapply(after: Ranges): Ranges =
      val before = after.map(undo)
      cond.fold(before)(cond => before.filter(cond) ++ after.filter(cond.negate))

  // Inclusive [from, to]
  case class Range(from: Long, to: Long):
    def size: Long                        = to - from + 1
    def map(f: Long => Long): Range       =
      val (a, b) = (f(from), f(to))
      Range(a.min(b), a.max(b))
    def filter(cond: Cond): Option[Range] =
      val r = cond match
        case Cond.GreaterThan(n) => Range(from.max(n + 1), to)
        case Cond.LessThan(n)    => Range(from, to.min(n - 1))
      Option.when(r.from <= r.to)(r)

  // Compact, sorted non-overlapping ranges.
  case class Ranges private (nonOverlapping: List[Range]):
    def map(f: Long => Long): Ranges = Ranges(nonOverlapping.map(_.map(f)))
    def filter(cond: Cond): Ranges   = Ranges(nonOverlapping.flatMap(_.filter(cond)))
    def ++(other: Ranges): Ranges    = Ranges(nonOverlapping ++ other.nonOverlapping)
    def size: Long                   = nonOverlapping.map(_.size).sum

  object Ranges:
    def apply(ranges: List[Range]): Ranges =
      val merged = ranges.sortBy(_.from).foldLeft(List.empty[Range]) {
        case (last :: done, r) if r.from <= last.to + 1 => Range(last.from, last.to.max(r.to)) :: done
        case (done, r)                                  => r :: done
      }
      new Ranges(merged.reverse)

  // What output do we get if input is 2026?
  // I initially just solved it by copying the code and running it :P
  def part1(program: P): P1 =
    program.foldLeft(2026L)((acc, update) => update(acc))

  // Which inputs result in 2026?
  def part2(program: P): P2 =
    program.foldRight(Ranges(List(Range(2026, 2026))))(_.unapply(_)).size

  private val op   = p"acc + $long".map((1, _)) | p"$long - acc".map((-1, _))
  private val cond = p" if acc > $long".as[Cond.GreaterThan] | p" if acc < $long".as[Cond.LessThan]
  val parser       = p"acc = $op${cond.?}".map { case ((sign, c), cond) => Update(sign, c, cond) }.lines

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
