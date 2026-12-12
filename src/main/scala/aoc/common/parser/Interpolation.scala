package aoc.common.parser

import aoc.common.parser.Res.{Fail, Ok}
import scala.annotation.tailrec

/** Runtime half of the p"..." interpolator: the macro turns p"$int,$int" into `Interpolation.parser(segments)`. */
object Interpolation:
  enum Segment:
    /** Literal text. `raw` is how it is written in the source, used to put the caret under the right character. */
    case Lit(text: String, raw: String, trace: Trace)

    /** A parser in a hole. Values of holes with `keep = false` (Parser[Unit]) are left out of the result. */
    case Hole(parser: Parser[Any], keep: Boolean, trace: Trace)

  /** Runs the segments in order. Yields (), the single kept value, or a tuple of the kept values. */
  def parser(segments: List[Segment]): Parser[Any] = (env, start) =>
    @tailrec def loop(rest: List[Segment], pos: Int, values: List[Any], hints: Failure): Res[Any] = rest match
      case Nil                                       => Ok(tupled(values.reverse), pos, hints)
      case Segment.Lit(text, raw, trace) :: tail     =>
        val matched = env.matching(pos, text)
        if matched == text.length then
          env.log(pos, s"${Console.GREEN}✔${Console.RESET} ${ParseError.show(text)}", trace)
          loop(tail, pos + matched, values, hints)
        else env.fail(pos + matched, ParseError.show(text), caretAt(trace, raw, matched)).withHints(hints)
      case Segment.Hole(parser, keep, trace) :: tail =>
        env.named(pos, "$" + trace.snippet, trace)(parser.run(_, pos)).mapFailure(_.inside(trace)) match
          case Ok(value, next, more) => loop(tail, next, if keep then value :: values else values, hints ++ more)
          case Fail(failure)         => Fail(hints ++ failure)
    loop(segments, start, Nil, Failure.none)

  private def tupled(values: List[Any]): Any = values match
    case Nil           => ()
    case single :: Nil => single
    case many          => Tuple.fromArray(many.toArray)

  /** The source position of character `index` of a literal: escapes like \n take more room in the source. */
  private def caretAt(literal: Trace, raw: String, index: Int): Trace =
    @tailrec def rawIndex(at: Int, remaining: Int): Int =
      if remaining == 0 || at >= raw.length then at
      else if raw(at) != '\\' then rawIndex(at + 1, remaining - 1)
      else if raw.lift(at + 1).contains('u') then rawIndex(at + 6, remaining - 1)
      else rawIndex(at + 2, remaining - 1)
    val col                                             = literal.col + rawIndex(0, index)
    literal.copy(col = col, endCol = col + 1)
end Interpolation
