package aoc.common.parser

import zio.prelude.{NonEmptyList, NonEmptyMap}

import aoc.common.data.Digit
import aoc.common.parser.Res.{Fail, Ok}
import neotype.common.{NonNegativeInt, PositiveInt}
import scala.annotation.tailrec
import scala.deriving.Mirror
import scala.language.implicitConversions

// Inspired by "Declarative vs Executable Encodings" https://www.youtube.com/watch?v=OD1Yr48-0Js&ab_channel=Ziverge
// Using executable encoding: a parser is a function from a position in the input to a result (see ParserRun.scala).
//
// File guide:
//   Parser.scala        the combinators and primitives (this file)
//   ParserDsl.scala     p"..." and short names, what a Day imports
//   ParserRun.scala     Res / Failure / Env: what running a parser produces
//   ParseError.scala    rendering a Failure as a compiler-style message
//   Interpolation.scala / ParserMacros.scala / Trace.scala   the machinery behind p"..." and source locations
trait Parser[+A]:
  self =>
  private[parser] def run(env: Env, pos: Int): Res[A]

  /** Parses the whole input (trailing whitespace is allowed). */
  def parse(s: String)(using trace: Trace): Either[ParseError, A] =
    run(Env(s), 0) match
      case Ok(a, next, _) if s.drop(next).forall(_.isWhitespace) => Right(a)
      case Ok(_, next, hints)                                    =>
        Left(ParseError(s, hints ++ Failure(next, "end of input", trace), trace))
      case Fail(failure)                                         => Left(ParseError(s, failure, trace))

  def unsafeParse(s: String)(using Trace): A = parse(s).fold(throw _, identity)

  // ---- transforming the result ----

  def map[B](f: A => B): Parser[B] = (env, pos) => self.run(env, pos).map(f)

  def as[B](b: => B): Parser[B] = map(_ => b)

  /** Builds case class `T` from the parsed tuple (or single value): `p"$int,$int".as[Pos]`. */
  def as[T](using shape: Parser.Shape[A, T]): Parser[T] = map(shape.build)

  /** Like map, but `f` can reject the value with a message that ends up in the parse error. */
  def emap[B](f: A => Either[String, B])(using trace: Trace): Parser[B] = (env, pos) =>
    self.run(env, pos) match
      case Ok(a, next, hints) => f(a).fold(env.fail(pos, _, trace).withHints(hints), Ok(_, next, hints))
      case fail: Fail         => fail

  def withFilter(f: A => Boolean)(using Trace): Parser[A] =
    emap(a => Either.cond(f(a), a, s"something passing the filter (got $a)"))

  // ---- sequencing ----

  def flatMap[B](f: A => Parser[B]): Parser[B] = (env, pos) =>
    self.run(env, pos) match
      case Ok(a, next, hints) => f(a).run(env, next).withHints(hints)
      case fail: Fail         => fail

  def *>[B](other: Parser[B]): Parser[B] = flatMap(_ => other)

  def <*[B](other: Parser[B]): Parser[A] = flatMap(a => other.as(a))

  def <*>[B](other: Parser[B]): Parser[(A, B)] = flatMap(a => other.map(a -> _))

  /** Runs `p` on the string this parser produced, which must be exactly the text this parser consumed. */
  def feedInto[B](p: Parser[B])(implicit ev: A <:< String, trace: Trace): Parser[B] = (env, pos) =>
    self.run(env, pos) match
      case Ok(a, next, hints) =>
        p.run(env.copy(text = ev(a)), 0).mapFailure(_.shift(pos)) match
          case Ok(b, _, more) => Ok(b, next, hints ++ more)
          case Fail(failure)  => Fail(hints ++ failure)
      case fail: Fail         => fail

  // ---- alternatives ----

  /** Tries this parser, and if it fails tries `other` from the same position. */
  infix def orElse[B >: A](other: Parser[B]): Parser[B] = (env, pos) =>
    self.run(env, pos) match
      case Fail(failure) => other.run(env, pos).withHints(failure)
      case ok            => ok

  def |[B >: A](other: Parser[B]): Parser[B] = orElse(other)

  infix def or[B](other: Parser[B]): Parser[A | B] = orElse[A | B](other)

  infix def orElseEither[B](other: Parser[B]): Parser[Either[A, B]] =
    self.map(Left(_)).orElse(other.map(Right(_)))

  def option: Parser[Option[A]] = self.map(Some(_)).orElse(Parser.succeed(None))

  def ? : Parser[Option[A]] = option

  // ---- repetition ----

  /** Zero or more, back to back. */
  def many: Parser[List[A]] = Parser.multiple(0, None, None)(self)

  /** One or more, back to back. */
  def many1: Parser[List[A]] = Parser.multiple(1, None, None)(self)

  def sepBy(separator: Parser[Any]): Parser[List[A]] = Parser.multiple(0, None, Some(separator))(self)

  def sepBy(separator: String)(using Trace): Parser[List[A]] = sepBy(Parser.eatString(separator))

  /** One per line. */
  def lines(using Trace): Parser[List[A]] = sepBy("\n")

  /** Separated by a blank line. */
  def blocks(using Trace): Parser[List[A]] = sepBy("\n\n")

  // ---- diagnostics ----

  /** Replaces whatever this parser says it expected (at its start position) with `name`. */
  def label(name: String)(using trace: Trace): Parser[A] = (env, pos) =>
    self.run(env, pos) match
      case Fail(failure) if failure.pos <= pos => Fail(Failure(pos, name, trace))
      case res                                 => res

  /** Prints every step taken by this parser and the parsers inside it. */
  def debug(using Trace): Parser[A] = debug(step = false)

  /** With `step = true` it waits for Enter after every step (type `c` + Enter to run to the end). */
  def debug(step: Boolean)(using trace: Trace): Parser[A] = (env, pos) =>
    env.copy(debugger = Some(Debugger(step))).named(pos, trace.snippet, trace)(self.run(_, pos))
end Parser

object Parser:

  /** Evidence that a parsed `A` (a tuple, or a single value) has the shape of case class `T`. */
  trait Shape[-A, +T]:
    def build(a: A): T

  object Shape:
    given tuple[A <: Tuple, T](using m: Mirror.ProductOf[T] { type MirroredElemTypes = A }): Shape[A, T]       =
      a => m.fromProduct(a)
    given single[A, T](using m: Mirror.ProductOf[T] { type MirroredElemTypes = A *: EmptyTuple }): Shape[A, T] =
      a => m.fromProduct(Tuple1(a))

  // ---- combinators ----

  def succeed[A](a: A): Parser[A] = (_, pos) => Ok(a, pos)

  def fail(using Trace): Parser[Nothing] = fail("nothing (Parser.fail)")

  def fail(expected: String)(using trace: Trace): Parser[Nothing] = (env, pos) => env.fail(pos, expected, trace)

  def oneOf[A](p: Parser[A], rest: Parser[A]*): Parser[A] = rest.foldLeft(p)(_ orElse _)

  def fromOption[A](o: Option[A])(using Trace): Parser[A] = o.fold(fail)(succeed)

  def when[A](cond: => Boolean)(p: => Parser[A]): Parser[Option[A]] =
    if cond then p.map(Some(_)) else Parser.succeed(None)

  def foreach[A](parsers: List[Parser[A]]): Parser[List[A]] =
    parsers.foldRight(succeed(List.empty[A]))((p, rest) => p.flatMap(a => rest.map(a :: _)))

  /** Between `min` and `max` repetitions of `p`. An element that fails after its separator matched does not consume
    * the separator either.
    */
  def multiple[A](min: Int, max: Option[Int], separator: Option[Parser[Any]])(p: Parser[A]): Parser[List[A]] =
    val following = separator.fold(p)(_ *> p)
    (env, start) =>
      @tailrec def loop(found: List[A], count: Int, pos: Int, hints: Failure): Res[List[A]] =
        def stop(hints: Failure) = if count >= min then Ok(found.reverse, pos, hints) else Fail(hints)
        if max.exists(count >= _) then stop(hints)
        else
          (if count == 0 then p else following).run(env, pos) match
            case Ok(a, next, more) if next > pos => loop(a :: found, count + 1, next, hints ++ more)
            case Ok(a, _, more)                  => Ok((a :: found).reverse, pos, hints ++ more) // no progress: stop
            case Fail(failure)                   => stop(hints ++ failure)
      loop(Nil, 0, start, Failure.none)

  def multipleWithStringSep[A](min: Int, max: Option[Int], separator: Option[String])(
    p: Parser[A]
  )(using Trace): Parser[List[A]] =
    multiple(min, max, separator.map(eatString))(p)

  def listOf[A](using Trace): Parser[A] => Parser[List[A]] = multipleWithStringSep(0, None, None)

  def atLeast[A](n: Int)(using Trace): Parser[A] => Parser[List[A]] = multipleWithStringSep(n, None, None)

  def atMost[A](n: Int)(using Trace): Parser[A] => Parser[List[A]] = multipleWithStringSep(0, Some(n), None)

  def exactly[A](n: Int)(using Trace): Parser[A] => Parser[List[A]] = multipleWithStringSep(n, Some(n), None)

  def separatedBy[A](separator: String)(using Trace): Parser[A] => Parser[List[A]] =
    multipleWithStringSep(0, None, Some(separator))

  def nonEmptyListOf[A](separator: String)(using Trace): Parser[A] => Parser[NonEmptyList[A]] =
    val parseList  = multipleWithStringSep[A](1, None, Some(separator))
    val toNonEmpty = (p: Parser[List[A]]) => p.map(list => NonEmptyList.fromIterableOption(list).get)
    parseList andThen toNonEmpty

  def filter[A](p: Parser[A])(using Trace): Parser[List[A]] =
    listOf(p.orElseEither(parseAnyChar)).map(_.collect { case Left(a) => a })

  // ---- looking at the input without consuming it ----

  /** The current offset: in the input, or in the line when used inside `feedInto`. */
  def offset: Parser[Int] = (_, pos) => Ok(pos, pos)

  def peekRemainingLen: Parser[Int] = (env, pos) => Ok(env.text.length - pos, pos)

  def peek: Parser[String] = (env, pos) => Ok(env.text.substring(pos), pos)

  def end(using Trace): Parser[Unit] = leaf("end of input")((in, pos) => Option.when(pos >= in.length)(() -> pos))

  // ---- primitives (defs taking a Trace, so that errors point at where *you* used them) ----

  /** A primitive: `f` returns the value and the next offset, or None if it does not match at this offset. */
  private def leaf[A](label: String)(f: (String, Int) => Option[(A, Int)])(using trace: Trace): Parser[A] =
    (env, pos) =>
      f(env.text, pos) match
        case None            => env.fail(pos, label, trace)
        case Some((a, next)) =>
          val what = a match
            case s: String => s"$label = ${ParseError.show(s)}"
            case _: Char   => label
            case other     => s"$label = $other"
          env.ok(pos, what, a, next, trace)

  /** The longest non-empty run of characters satisfying `f`. */
  private def takeWhile1(label: String)(f: Char => Boolean)(using Trace): Parser[String] = leaf(label) { (in, pos) =>
    val end = in.indexWhere(!f(_), pos) match
      case -1 => in.length
      case i  => i
    Option.when(end > pos)(in.substring(pos, end) -> end)
  }

  def parseString(s: String)(using trace: Trace): Parser[String] = (env, pos) =>
    val matched = env.matching(pos, s)
    if matched == s.length then env.ok(pos, ParseError.show(s), s, pos + matched, trace)
    else env.fail(pos + matched, ParseError.show(s), trace)

  def eatString(yummy: String)(using Trace): Parser[Unit] = parseString(yummy).as(())

  def eatNewLine(using Trace): Parser[Unit] = eatString("\n") orElse eatString("\r\n")

  def parseChar(c: Char)(using Trace): Parser[Char] = leaf(ParseError.show(c.toString)) { (in, pos) =>
    Option.when(pos < in.length && in(pos) == c)(c -> (pos + 1))
  }

  def parseAnyChar(using Trace): Parser[Char] = leaf("any character") { (in, pos) =>
    Option.when(pos < in.length)(in(pos) -> (pos + 1))
  }

  def charMap[A](mapping: NonEmptyMap[Char, A])(using Trace): Parser[A] =
    mapping.map { case (c, a) => Parser.parseChar(c).as(a) }.reduce(_ orElse _)

  def charMap[A](elem: (Char, A), others: (Char, A)*)(using Trace): Parser[A] = charMap(NonEmptyMap(elem, others))

  def parseAnyString(using Trace): Parser[String] =
    leaf("rest of input")((in, pos) => Some(in.substring(pos) -> in.length))

  def parseStringOfLen(len: Int)(using Trace): Parser[String] = leaf(s"$len characters") { (in, pos) =>
    Option.when(in.length - pos >= len)(in.substring(pos, pos + len) -> (pos + len))
  }

  def parseWord(using Trace): Parser[String] = takeWhile1("word")(!_.isWhitespace)

  def parseAlphaWord(using Trace): Parser[String] = takeWhile1("letters")(_.isLetter)

  def parseNonEmptyLine(using Trace): Parser[String] = takeWhile1("non-empty line")(_ != '\n')

  def parseLine(using Trace): Parser[String] = parseNonEmptyLine.orElse(succeed(""))

  def eatSpaces(using Trace): Parser[Unit] = takeWhile1("spaces")(_.isSpaceChar).as(())

  def parseDigit(using Trace): Parser[Digit] = leaf("digit") { (in, pos) =>
    Option.when(pos < in.length && in(pos).isDigit)(
      Digit.makeOrThrow(NonNegativeInt.makeOrThrow(in(pos).asDigit)) -> (pos + 1)
    )
  }

  def parsePositiveInt(base: Int)(using Trace): Parser[BigInt] =
    val validChars: Set[Char] =
      (0 until base).map(i => if i < 10 then ('0' + i).toChar else ('a' + (i - 10)).toChar).toSet
    takeWhile1(if base == 10 then "number" else s"base-$base number")(validChars.contains).map(BigInt(_, base))

  def parseBigInt(base: Int)(using Trace): Parser[BigInt] =
    (eatString("-") *> parsePositiveInt(base).map(-_)) orElse parsePositiveInt(base)

  def parseInt(base: Int)(using Trace): Parser[Int] =
    parseBigInt(base).emap(bi => Either.cond(bi.isValidInt, bi.toInt, s"number that fits in an Int (got $bi)"))

  def parseLong(base: Int)(using Trace): Parser[Long] =
    parseBigInt(base).emap(bi => Either.cond(bi.isValidLong, bi.toLong, s"number that fits in a Long (got $bi)"))

  def parsePositiveIntTyped(base: Int)(using Trace): Parser[PositiveInt] =
    parsePositiveInt(base).emap(bi =>
      if bi.isValidInt then PositiveInt.make(bi.toInt).left.map(_ => s"positive number (got $bi)")
      else Left(s"number that fits in an Int (got $bi)")
    )

  def parseIntOfLen(len: Int, base: Int)(using Trace): Parser[Int] = parseStringOfLen(len).feedInto(parseInt(base))

  def parseIntOfLen(len: Int)(using Trace): Parser[Int] = parseIntOfLen(len, 10)

  implicit def stringToParser(s: String)(using Trace): Parser[Unit] = eatString(s)
end Parser
