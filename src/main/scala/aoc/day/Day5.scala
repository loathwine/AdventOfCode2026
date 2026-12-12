package aoc.day

import zio.*

import aoc.common.{GraphUtil, Parser}
import aoc.common.Input.InputString
import aoc.common.ParserDsl.*
import aoc.common.data.Digit
import aoc.day.DayCase.{Puzzle, Test}

/*
  This is basically a graph problem. Clicking 3 buttons corresponds to BFS search with depth 3.
  Vertex is whatever number the microwave shows. Was fun to write a generic BFS that can be reused, and trying to use View more.
 */
object Day5 extends Day:
  type P1 = BigInt
  type P2 = BigInt

  type State = BigInt

  enum Button:
    case Append(n: Digit)
    case Mul(n: Digit)
    case Div(n: Digit)
    case Replace(x: Digit, y: Digit)
    case Oct
    case Bksp

  import Button.*

  def click(at: State, button: Button): State = button match
    case Append(n)     => at * 10 + n
    case Mul(n)        => at * n
    case Div(n)        => at / n
    case Replace(x, y) => BigInt(at.toString().replace(x.toString, y.toString))
    case Oct           => BigInt(at.toString(8))
    case Bksp          => at / 10

  val buttonParser: Parser[Button] =
    p"[$digit]".as[Append] | p"[*$digit]".as[Mul] | p"[/$digit]".as[Div] | p"[$digit->$digit]".as[Replace] |
      p"[oct]".as(Oct) | p"[bksp]".as(Bksp)

  def part1(in: String): Task[P1] = ZIO.attempt {
    val buttons = buttonParser.sepBy(" ").unsafeParse(in)
    GraphUtil.bfs(BigInt(0), at => buttons.map(click(at, _))).take(4).flatten.sum
  }

  def part2(in: String): Task[P2] = ZIO.attempt {
    val buttons = buttonParser.sepBy(" ").unsafeParse(in)

    def clickLimited(at: State, button: Button): State =
      val res = click(at, button)
      if res > 9999 then at else res

    GraphUtil.bfs(BigInt(0), at => buttons.map(clickLimited(at, _))).flatten.sum
  }

  val cases: List[DayCase[P1, P2]] = List(
    Test("example", InputString("[9] [*9] [/2] [1->9] [oct] [bksp]"), 4268, 35332647),
    Puzzle(puzzleInput, 17893, 45651060)
  )
end Day5
