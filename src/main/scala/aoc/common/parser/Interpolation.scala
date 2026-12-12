package aoc.common.parser

import aoc.common.parser.DebugSession.Kind
import aoc.common.parser.Res.{Fail, Ok}
import scala.annotation.tailrec

/** Runtime half of the p"..." interpolator. */
object Interpolation:
  enum Segment:
    /** Literal text. `raw` is how it is written in the source, used to put the caret under the right character. */
    case Lit(text: String, raw: String, trace: Trace)

    /** A parser in a hole. */
    case Hole(parser: Parser[Any], trace: Trace)

  /** `literals(i)` is the text before hole `i`; the last entry is the text after the last hole. */
  def parser(literals: List[List[Segment]], holes: List[Segment]): Parser[Any] =
    parser(literals.zipAll(holes.map(Some(_)), Nil, None).flatMap((before, hole) => before ++ hole))

  /** Runs the segments in order. Yields (), the single hole value, or a tuple of the hole values. */
  def parser(segments: List[Segment]): Parser[Any] = (env, start) =>
    @tailrec def loop(rest: List[Segment], pos: Int, values: List[Any], hints: Failure): Res[Any] = rest match
      case Nil                                   => Ok(tupled(values.reverse), pos, hints)
      case Segment.Lit(text, raw, trace) :: tail =>
        val matched = env.matching(pos, text)
        if matched == text.length then
          env.ok(pos, ParseError.show(text), (), pos + matched, trace)
          loop(tail, pos + matched, values, hints)
        else env.fail(pos + matched, ParseError.show(text), caretAt(trace, raw, matched)).withHints(hints)
      case Segment.Hole(parser, trace) :: tail   =>
        env.group(Kind.Hole, pos, "$" + trace.snippet, trace)(parser.run(env, pos)).mapFailure(_.inside(trace)) match
          case Ok(value, next, more) => loop(tail, next, value :: values, hints ++ more)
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

/** What `p` in p"$int,$int" is: the literal text, waiting to be applied to the parsers in the holes.
  *
  * It is an object with one plain `apply` per number of holes because that is the only shape IntelliJ shows the right
  * type for. A single macro computing the type, a match type, and overloads of `p` itself were all tried: IntelliJ
  * shows Parser[Any] or Parser[Unit] for those.
  */
final class Interpolator(val literals: List[List[Interpolation.Segment]]):
  inline def apply(): Parser[Unit]                                                                            = ${ ParserMacros.holes[Unit]('this) }
  inline def apply[A](inline a: Parser[A]): Parser[A]                                                         =
    ${ ParserMacros.holes[A]('this, 'a) }
  inline def apply[A, B](inline a: Parser[A], inline b: Parser[B]): Parser[(A, B)]                            =
    ${ ParserMacros.holes[(A, B)]('this, 'a, 'b) }
  inline def apply[A, B, C](inline a: Parser[A], inline b: Parser[B], inline c: Parser[C]): Parser[(A, B, C)] =
    ${ ParserMacros.holes[(A, B, C)]('this, 'a, 'b, 'c) }
  inline def apply[A, B, C, D](
    inline a: Parser[A],
    inline b: Parser[B],
    inline c: Parser[C],
    inline d: Parser[D]
  ): Parser[(A, B, C, D)]                                                                                     =
    ${ ParserMacros.holes[(A, B, C, D)]('this, 'a, 'b, 'c, 'd) }
  inline def apply[A, B, C, D, E](
    inline a: Parser[A],
    inline b: Parser[B],
    inline c: Parser[C],
    inline d: Parser[D],
    inline e: Parser[E]
  ): Parser[(A, B, C, D, E)]                                                                                  =
    ${ ParserMacros.holes[(A, B, C, D, E)]('this, 'a, 'b, 'c, 'd, 'e) }
  inline def apply[A, B, C, D, E, F](
    inline a: Parser[A],
    inline b: Parser[B],
    inline c: Parser[C],
    inline d: Parser[D],
    inline e: Parser[E],
    inline f: Parser[F]
  ): Parser[(A, B, C, D, E, F)]                                                                               =
    ${ ParserMacros.holes[(A, B, C, D, E, F)]('this, 'a, 'b, 'c, 'd, 'e, 'f) }
  inline def apply[A, B, C, D, E, F, G](
    inline a: Parser[A],
    inline b: Parser[B],
    inline c: Parser[C],
    inline d: Parser[D],
    inline e: Parser[E],
    inline f: Parser[F],
    inline g: Parser[G]
  ): Parser[(A, B, C, D, E, F, G)]                                                                            =
    ${ ParserMacros.holes[(A, B, C, D, E, F, G)]('this, 'a, 'b, 'c, 'd, 'e, 'f, 'g) }
  inline def apply[A, B, C, D, E, F, G, H](
    inline a: Parser[A],
    inline b: Parser[B],
    inline c: Parser[C],
    inline d: Parser[D],
    inline e: Parser[E],
    inline f: Parser[F],
    inline g: Parser[G],
    inline h: Parser[H]
  ): Parser[(A, B, C, D, E, F, G, H)]                                                                         =
    ${ ParserMacros.holes[(A, B, C, D, E, F, G, H)]('this, 'a, 'b, 'c, 'd, 'e, 'f, 'g, 'h) }
  inline def apply[A, B, C, D, E, F, G, H, I](
    inline a: Parser[A],
    inline b: Parser[B],
    inline c: Parser[C],
    inline d: Parser[D],
    inline e: Parser[E],
    inline f: Parser[F],
    inline g: Parser[G],
    inline h: Parser[H],
    inline i: Parser[I]
  ): Parser[(A, B, C, D, E, F, G, H, I)]                                                                      =
    ${ ParserMacros.holes[(A, B, C, D, E, F, G, H, I)]('this, 'a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i) }
  inline def apply[A, B, C, D, E, F, G, H, I, J](
    inline a: Parser[A],
    inline b: Parser[B],
    inline c: Parser[C],
    inline d: Parser[D],
    inline e: Parser[E],
    inline f: Parser[F],
    inline g: Parser[G],
    inline h: Parser[H],
    inline i: Parser[I],
    inline j: Parser[J]
  ): Parser[(A, B, C, D, E, F, G, H, I, J)]                                                                   =
    ${ ParserMacros.holes[(A, B, C, D, E, F, G, H, I, J)]('this, 'a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j) }
  inline def apply[A, B, C, D, E, F, G, H, I, J, K](
    inline a: Parser[A],
    inline b: Parser[B],
    inline c: Parser[C],
    inline d: Parser[D],
    inline e: Parser[E],
    inline f: Parser[F],
    inline g: Parser[G],
    inline h: Parser[H],
    inline i: Parser[I],
    inline j: Parser[J],
    inline k: Parser[K]
  ): Parser[(A, B, C, D, E, F, G, H, I, J, K)]                                                                =
    ${ ParserMacros.holes[(A, B, C, D, E, F, G, H, I, J, K)]('this, 'a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k) }
  inline def apply[A, B, C, D, E, F, G, H, I, J, K, L](
    inline a: Parser[A],
    inline b: Parser[B],
    inline c: Parser[C],
    inline d: Parser[D],
    inline e: Parser[E],
    inline f: Parser[F],
    inline g: Parser[G],
    inline h: Parser[H],
    inline i: Parser[I],
    inline j: Parser[J],
    inline k: Parser[K],
    inline l: Parser[L]
  ): Parser[(A, B, C, D, E, F, G, H, I, J, K, L)]                                                             =
    ${ ParserMacros.holes[(A, B, C, D, E, F, G, H, I, J, K, L)]('this, 'a, 'b, 'c, 'd, 'e, 'f, 'g, 'h, 'i, 'j, 'k, 'l) }
end Interpolator
