package aoc.common

import zio.prelude.{NonEmptyList, NonEmptyMap}

import aoc.common.Parser.{Ctx, Fail, Ok, Res}
import aoc.common.data.Digit
import neotype.common.{NonNegativeInt, PositiveInt}
import scala.collection.mutable.ListBuffer
import scala.deriving.Mirror
import scala.language.implicitConversions
import scala.util.control.NoStackTrace

// Inspired by "Declarative vs Executable Encodings" https://www.youtube.com/watch?v=OD1Yr48-0Js&ab_channel=Ziverge
// Using executable encoding.
//
// A parser runs over (input, offset). Failures are not returned as values but recorded in the run's Ctx, which keeps
// the failures that got furthest into the input together with the source location (Trace) of the parser expression that
// produced them. That is what lets ParseError print both the input and your parser code with a caret.
trait Parser[+A]:
  self =>
  private[common] def run(ctx: Ctx, pos: Int): Res[A]

  /** Parses the whole input (trailing whitespace is allowed). */
  def parse(s: String)(using trace: Trace): Either[ParseError, A] =
    val ctx = Ctx(s)
    run(ctx, 0) match
      case Ok(a, next) if s.drop(next).forall(_.isWhitespace) => Right(a)
      case Ok(_, next)                                        =>
        ctx.fail(next, "end of input", trace)
        Left(ctx.error(trace))
      case Fail                                               => Left(ctx.error(trace))

  def unsafeParse(s: String)(using Trace): A = parse(s).fold(throw _, identity)

  def flatMap[B](f: A => Parser[B]): Parser[B] = (ctx, pos) =>
    self.run(ctx, pos) match
      case Ok(a, next) => f(a).run(ctx, next)
      case Fail        => Fail

  def map[B](f: A => B): Parser[B] = (ctx, pos) =>
    self.run(ctx, pos) match
      case Ok(a, next) => Ok(f(a), next)
      case Fail        => Fail

  /** Like map, but `f` can reject the value with a message that ends up in the parse error. */
  def emap[B](f: A => Either[String, B])(using trace: Trace): Parser[B] = (ctx, pos) =>
    self.run(ctx, pos) match
      case Ok(a, next) =>
        f(a) match
          case Right(b)  => Ok(b, next)
          case Left(msg) => ctx.fail(pos, msg, trace)
      case Fail        => Fail

  def withFilter(f: A => Boolean)(using Trace): Parser[A] =
    emap(a => Either.cond(f(a), a, s"something passing the filter (got $a)"))

  /** Runs `p` on the string this parser produced. */
  def feedInto[B](p: Parser[B])(implicit ev: A <:< String, trace: Trace): Parser[B] = (ctx, pos) =>
    self.run(ctx, pos) match
      case Ok(a, next) =>
        val sub = Ctx(ev(a))
        p.run(sub, 0) match
          case Ok(b, _) => Ok(b, next)
          case Fail     => ctx.fail(pos + math.max(sub.furthest, 0), sub.expectedLabels, trace)
      case Fail        => Fail

  def *>[B](other: Parser[B]): Parser[B] = flatMap(_ => other)

  def <*[B](other: Parser[B]): Parser[A] = flatMap(a => other.as(a))

  def <*>[B](other: Parser[B]): Parser[(A, B)] = flatMap(a => other.map(a -> _))

  infix def or[B](other: Parser[B]): Parser[A | B] = orElse[A | B](other)

  infix def orElse[B >: A](other: Parser[B]): Parser[B] = (ctx, pos) =>
    self.run(ctx, pos) match
      case Fail    => other.run(ctx, pos)
      case success => success

  /** Alternative: try this parser, and if it fails try `other` from the same position. */
  def |[B >: A](other: Parser[B]): Parser[B] = orElse(other)

  infix def orElseEither[B](other: Parser[B]): Parser[Either[A, B]] =
    self.map(Left(_)).orElse(other.map(Right(_)))

  def as[B](b: => B): Parser[B] = map(_ => b)

  /** Builds case class `T` from the parsed tuple (or single value): `p"$int,$int".as[Pos]`. */
  def as[T](using shape: Parser.Shape[A, T]): Parser[T] = map(shape.build)

  def option: Parser[Option[A]] = (ctx, pos) =>
    self.run(ctx, pos) match
      case Ok(a, next) => Ok(Some(a), next)
      case Fail        => Ok(None, pos)

  def ? : Parser[Option[A]] = option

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

  /** Replaces whatever this parser says it expected (at its start position) with `name`. */
  def label(name: String)(using trace: Trace): Parser[A] = (ctx, pos) =>
    val (furthest, expected) = (ctx.furthest, ctx.expected)
    self.run(ctx, pos) match
      case Fail if ctx.furthest <= pos =>
        ctx.furthest = furthest
        ctx.expected = expected
        ctx.fail(pos, name, trace)
      case res                         => res

  /** Prints every step taken by this parser and the parsers inside it. */
  def debug(using Trace): Parser[A] = debug(step = false)

  /** With `step = true` it waits for Enter after every step (type `c` + Enter to run to the end). */
  def debug(step: Boolean)(using trace: Trace): Parser[A] = (ctx, pos) =>
    val outer = ctx.dbg
    ctx.dbg = Some(Parser.Debug(step))
    val res   = ctx.logged(pos, trace.snippet, trace)(self.run(ctx, pos))
    ctx.dbg = outer
    res
end Parser

object Parser:
  private[common] sealed trait Res[+A]
  private[common] final case class Ok[+A](value: A, next: Int) extends Res[A]
  private[common] case object Fail                             extends Res[Nothing]

  /** `label` was expected by the parser at `trace`, which was running inside the p"..." holes in `frames`. */
  final case class Expectation(label: String, trace: Trace, frames: List[Trace])

  private[common] final class Debug(var step: Boolean)

  /** Mutable state of one parser run. */
  private[common] final class Ctx(val in: String):
    var furthest: Int               = -1
    var expected: List[Expectation] = Nil
    var frames: List[Trace]         = Nil
    var dbg: Option[Debug]          = None
    var depth: Int                  = 0

    def fail(pos: Int, label: String, trace: Trace): Res[Nothing] =
      if pos > furthest then
        furthest = pos
        expected = Nil
      if pos == furthest then expected = Expectation(label, trace, frames) :: expected
      log(pos, s"${Console.RED}✗${Console.RESET} expected $label", trace)
      Fail

    def expectedLabels: String = ParseError.oneOf(expected.reverse.map(_.label).distinct)

    def error(trace: Trace): ParseError = ParseError(in, math.max(furthest, 0), expected.reverse, trace)

    def log(pos: Int, msg: => String, trace: Trace): Unit =
      dbg.foreach { d =>
        val (line, col) = ParseError.lineCol(in, pos)
        val where       = f"$line%4d:$col%-4d"
        val rest        = ParseError.show(in.substring(pos, math.min(in.length, pos + 24)))
        val src         = if trace eq Trace.unknown then "" else s"  (${trace.file}:${trace.line})"
        println(
          s"${Console.BLUE}$where${Console.RESET} ${"│ " * depth}$msg  ${Console.BLUE}at $rest$src${Console.RESET}"
        )
        // readLine gives null (hence the Option) when there is no stdin; "c" means continue without stepping.
        if d.step && Option(scala.io.StdIn.readLine()).forall(_ == "c") then d.step = false
      }

    /** Logs entering and leaving a named parser when debugging. */
    def logged[A](pos: Int, name: => String, trace: Trace)(body: => Res[A]): Res[A] =
      if dbg.isEmpty then body
      else
        log(pos, s"▶ $name", trace)
        depth += 1
        val res = body
        depth -= 1
        res match
          case Ok(a, next) => log(next, s"${Console.GREEN}✔${Console.RESET} $name = $a", Trace.unknown)
          case Fail        => log(pos, s"${Console.RED}✗${Console.RESET} $name", Trace.unknown)
        res
  end Ctx

  /** A primitive: `f` returns the value and the next offset, or None if it does not match at this offset. */
  private def leaf[A](label: String)(f: (String, Int) => Option[(A, Int)])(using trace: Trace): Parser[A] =
    (ctx, pos) =>
      f(ctx.in, pos) match
        case None            => ctx.fail(pos, label, trace)
        case Some((a, next)) =>
          val value = a match
            case s: String => " = " + ParseError.show(s)
            case _: Char   => ""
            case other     => s" = $other"
          ctx.log(pos, s"${Console.GREEN}✔${Console.RESET} $label$value", trace)
          Ok(a, next)

  private def takeWhile1(label: String)(f: Char => Boolean)(using Trace): Parser[String] = leaf(label) { (in, pos) =>
    var end = pos
    while end < in.length && f(in(end)) do end += 1
    Option.when(end > pos)(in.substring(pos, end) -> end)
  }

  /** Evidence that a parsed `A` (a tuple, or a single value) has the shape of case class `T`. */
  trait Shape[-A, +T]:
    def build(a: A): T

  object Shape:
    given tuple[A <: Tuple, T](using m: Mirror.ProductOf[T] { type MirroredElemTypes = A }): Shape[A, T]       =
      a => m.fromProduct(a)
    given single[A, T](using m: Mirror.ProductOf[T] { type MirroredElemTypes = A *: EmptyTuple }): Shape[A, T] =
      a => m.fromProduct(Tuple1(a))

  // ---- p"..." interpolator runtime (the macro in ParserDsl generates calls to `interpolated`) ----

  enum Segment:
    /** Literal text; `raw` is how it is written in the source, used to put the caret under the right character. */
    case Lit(text: String, raw: String, trace: Trace)
    case Hole(parser: Parser[Any], keep: Boolean, trace: Trace)

  def interpolated(segments: List[Segment]): Parser[Any] = (ctx, start) =>
    val values = ListBuffer.empty[Any]
    var pos    = start
    val it     = segments.iterator
    var ok     = true
    while ok && it.hasNext do
      it.next() match
        case Segment.Lit(text, raw, trace)     =>
          val same = commonPrefix(ctx.in, pos, text)
          if same == text.length then
            ctx.log(pos, s"${Console.GREEN}✔${Console.RESET} ${ParseError.show(text)}", trace)
            pos += same
          else
            val rawIdx = rawIndex(raw, same)
            ctx.fail(
              pos + same,
              ParseError.show(text),
              trace.copy(col = trace.col + rawIdx, endCol = trace.col + rawIdx + 1)
            )
            ok = false
        case Segment.Hole(parser, keep, trace) =>
          val outer = ctx.frames
          ctx.frames = trace :: outer
          val res   = ctx.logged(pos, "$" + trace.snippet, trace)(parser.run(ctx, pos))
          ctx.frames = outer
          res match
            case Ok(a, next) =>
              if keep then values += a
              pos = next
            case Fail        => ok = false
    end while
    if !ok then Fail
    else
      values.size match
        case 0 => Ok((), pos)
        case 1 => Ok(values.head, pos)
        case _ => Ok(Tuple.fromArray(values.toArray), pos)

  private def commonPrefix(in: String, pos: Int, text: String): Int =
    var i = 0
    while i < text.length && pos + i < in.length && in(pos + i) == text(i) do i += 1
    i

  /** Index in the raw (escaped) source text corresponding to index `i` of the unescaped text. */
  private def rawIndex(raw: String, i: Int): Int =
    var r = 0
    var n = 0
    while n < i && r < raw.length do
      r += (if raw(r) == '\\' && r + 1 < raw.length then if raw(r + 1) == 'u' then 6 else 2 else 1)
      n += 1
    r

  // ---- combinators ----

  def succeed[A](a: A): Parser[A] = (_, pos) => Ok(a, pos)

  def fail(using trace: Trace): Parser[Nothing] = fail("nothing (Parser.fail)")

  def fail(expected: String)(using trace: Trace): Parser[Nothing] = (ctx, pos) => ctx.fail(pos, expected, trace)

  def oneOf[A](p: Parser[A], rest: Parser[A]*): Parser[A] =
    if rest.isEmpty then p else rest.prepended(p).reduce(_ orElse _)

  def fromOption[A](o: Option[A])(using Trace): Parser[A] = o.fold(fail)(succeed)

  def peekRemainingLen: Parser[Int] = (ctx, pos) => Ok(ctx.in.length - pos, pos)

  def peek: Parser[String] = (ctx, pos) => Ok(ctx.in.substring(pos), pos)

  def when[A](cond: => Boolean)(p: => Parser[A]): Parser[Option[A]] =
    if cond then p.map(Some(_)) else Parser.succeed(None)

  /** If an element fails after its separator matched, the separator is not consumed either. */
  def multiple[A](min: Int, max: Option[Int], separator: Option[Parser[Any]])(p: Parser[A]): Parser[List[A]] =
    (ctx, start) =>
      val buf  = ListBuffer.empty[A]
      var pos  = start
      var more = true
      while more && max.forall(buf.size < _) do
        val elemStart = separator match
          case Some(sep) if buf.nonEmpty =>
            sep.run(ctx, pos) match
              case Ok(_, next) => next
              case Fail        => -1
          case _                         => pos
        if elemStart < 0 then more = false
        else
          p.run(ctx, elemStart) match
            case Ok(a, next) =>
              buf += a
              if next == pos then more = false // no progress: stop instead of looping forever
              pos = next
            case Fail        => more = false
      if buf.size >= min then Ok(buf.toList, pos) else Fail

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

  def foreach[A](parsers: List[Parser[A]]): Parser[List[A]] = parsers match
    case Nil          => succeed(Nil)
    case head :: tail => head.flatMap(a => foreach(tail).map(a :: _))

  def filter[A](p: Parser[A])(using Trace): Parser[List[A]] =
    listOf(p.orElseEither(parseAnyChar)).map(_.collect { case Left(a) =>
      a
    })

  // ---- primitives (defs taking a Trace, so that errors point at where *you* used them) ----

  def parseChar(c: Char)(using Trace): Parser[Char] = leaf(ParseError.show(c.toString)) { (in, pos) =>
    Option.when(pos < in.length && in(pos) == c)(c -> (pos + 1))
  }

  def parseAnyChar(using Trace): Parser[Char] = leaf("any character") { (in, pos) =>
    Option.when(pos < in.length)(in(pos) -> (pos + 1))
  }

  def charMap[A](mapping: NonEmptyMap[Char, A])(using Trace): Parser[A] =
    mapping.map { case (c, a) => Parser.parseChar(c).as(a) }.reduce(_ orElse _)

  def charMap[A](elem: (Char, A), others: (Char, A)*)(using Trace): Parser[A] = charMap(NonEmptyMap(elem, others))

  def parseString(s: String)(using trace: Trace): Parser[String] = (ctx, pos) =>
    val same = commonPrefix(ctx.in, pos, s)
    if same == s.length then
      ctx.log(pos, s"${Console.GREEN}✔${Console.RESET} ${ParseError.show(s)}", trace)
      Ok(s, pos + same)
    else ctx.fail(pos + same, ParseError.show(s), trace)

  def eatString(yummy: String)(using Trace): Parser[Unit] = parseString(yummy).as(())

  def parseAnyString(using Trace): Parser[String] =
    leaf("rest of input")((in, pos) => Some(in.substring(pos) -> in.length))

  def eatNewLine(using Trace): Parser[Unit] = eatString("\n") orElse eatString("\r\n")

  def parseWord(using Trace): Parser[String] = takeWhile1("word")(!_.isWhitespace)

  def parseLine(using Trace): Parser[String] = leaf("line") { (in, pos) =>
    val end = in.indexOf('\n', pos) match
      case -1 => in.length
      case i  => i
    Some(in.substring(pos, end) -> end)
  }

  def parseNonEmptyLine(using Trace): Parser[String] = takeWhile1("non-empty line")(_ != '\n')

  def parseAlphaWord(using Trace): Parser[String] = takeWhile1("letters")(_.isLetter)

  def eatSpaces(using Trace): Parser[Unit] = takeWhile1("spaces")(_.isSpaceChar).as(())

  def parseStringOfLen(len: Int)(using Trace): Parser[String] = leaf(s"$len characters") { (in, pos) =>
    Option.when(in.length - pos >= len)(in.substring(pos, pos + len) -> (pos + len))
  }

  def parsePositiveInt(base: Int)(using Trace): Parser[BigInt] =
    val validChars: Set[Char] =
      (0 until base).map(i => if i < 10 then ('0' + i).toChar else ('a' + (i - 10)).toChar).toSet
    takeWhile1(if base == 10 then "number" else s"base-$base number")(validChars.contains).map(BigInt(_, base))

  def parsePositiveIntTyped(base: Int)(using Trace): Parser[PositiveInt] =
    parsePositiveInt(base).emap(bi =>
      if bi.isValidInt then PositiveInt.make(bi.toInt).left.map(_ => s"positive number (got $bi)")
      else Left(s"number that fits in an Int (got $bi)")
    )

  def parseBigInt(base: Int)(using Trace): Parser[BigInt] =
    (eatString("-") *> parsePositiveInt(base).map(-_)) orElse parsePositiveInt(base)

  def parseInt(base: Int)(using Trace): Parser[Int] =
    parseBigInt(base).emap(bi => Either.cond(bi.isValidInt, bi.toInt, s"number that fits in an Int (got $bi)"))

  def parseDigit(using Trace): Parser[Digit] = leaf("digit") { (in, pos) =>
    Option.when(pos < in.length && in(pos).isDigit)(
      Digit.makeOrThrow(NonNegativeInt.makeOrThrow(in(pos).asDigit)) -> (pos + 1)
    )
  }

  def parseLong(base: Int)(using Trace): Parser[Long] =
    parseBigInt(base).emap(bi => Either.cond(bi.isValidLong, bi.toLong, s"number that fits in a Long (got $bi)"))

  def parseIntOfLen(len: Int, base: Int)(using Trace): Parser[Int] = parseStringOfLen(len).feedInto(parseInt(base))

  def parseIntOfLen(len: Int)(using Trace): Parser[Int] = parseIntOfLen(len, 10)

  implicit def stringToParser(s: String)(using Trace): Parser[Unit] = eatString(s)
end Parser

/** Thrown by `unsafeParse`. The message shows the input and the parser source code, each with a caret. */
final class ParseError(val input: String, val pos: Int, val expected: List[Parser.Expectation], val startedAt: Trace)
    extends RuntimeException
    with NoStackTrace:
  import ParseError.*

  override def getMessage: String = render

  def render: String =
    val (line, col) = lineCol(input, pos)
    val found       = if pos >= input.length then "end of input" else show(input(pos).toString)
    val labels      = oneOf(expected.map(_.label).distinct)
    val sb          = StringBuilder()
    sb ++= s"Parse error at input line $line, column $col: expected $labels but found $found\n\n"

    val inputLines                = input.linesWithSeparators.map(_.stripLineEnd).toVector
    val current                   = inputLines.lift(line - 1).getOrElse("")
    val from                      = if current.length <= maxWidth then 0 else math.max(0, col - 1 - maxWidth * 2 / 3)
    def window(s: String): String =
      (if from > 0 then "…" else "") + s.slice(from, from + maxWidth) + (if s.length > from + maxWidth then "…" else "")
    val pad                       = (col - 1 - from) + (if from > 0 then 1 else 0)
    if line > 1 then sb ++= gutter(line - 1) + window(inputLines(line - 2)) + "\n"
    sb ++= gutter(line) + window(current) + "\n"
    sb ++= gutter() + " " * pad + red("^ expected " + labels) + "\n"

    // One block of source code per distinct parser expression that could have continued here.
    val groups =
      expected.groupBy(e => (e.trace.copy(text = ""), e.frames)).values.toList.sortBy(g => expected.indexOf(g.head))
    groups.take(maxGroups).foreach { group =>
      val e     = group.head
      // A parser created inside a p"..." only knows the position of the whole p"...": the hole is more precise.
      val sites = if e.frames.headOption.exists(e.trace.contains) then e.frames else e.trace :: e.frames
      sites.zipWithIndex.foreach { (site, i) =>
        val name = if e.frames.contains(site) then "$" + site.snippet + " at " else ""
        if i == 0 then sb ++= s"\n${oneOf(group.map(_.label).distinct)} is expected by $name${site.location}\n"
        else sb ++= s"  used as $name${site.location}\n"
        sb ++= source(site)
      }
    }
    if groups.size > maxGroups then sb ++= s"\n… and ${groups.size - maxGroups} more alternatives\n"
    sb ++= s"\nparse started at ${startedAt.location}\n"
    sb.result()
  end render
end ParseError

object ParseError:
  private val maxWidth  = 110
  private val maxGroups = 6

  private def red(s: String)    = s"${Console.RED}$s${Console.RESET}"
  private def gutter(line: Int) = f"$line%5d | "
  private def gutter()          = "      | "
  private def source(t: Trace)  =
    if t eq Trace.unknown then ""
    else gutter(t.line) + t.text + "\n" + gutter() + " " * t.col + red("^" * math.max(1, t.lineEndCol - t.col)) + "\n"

  /** 1-based line and column of an offset. */
  def lineCol(in: String, pos: Int): (Int, Int) =
    val before = in.substring(0, math.min(pos, in.length))
    (before.count(_ == '\n') + 1, before.length - before.lastIndexOf('\n'))

  /** Quoted, with whitespace made visible. */
  def show(s: String): String =
    "\"" + s.flatMap {
      case '\n' => "\\n"
      case '\t' => "\\t"
      case '\r' => "\\r"
      case '"'  => "\\\""
      case c    => c.toString
    } + "\""

  def oneOf(labels: List[String]): String = labels match
    case Nil      => "nothing"
    case l :: Nil => l
    case ls       => ls.init.mkString(", ") + " or " + ls.last
end ParseError
