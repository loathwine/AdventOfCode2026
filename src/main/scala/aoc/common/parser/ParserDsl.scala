package aoc.common.parser

import aoc.common.data.Digit
import neotype.common.NonNegativeInt
import aoc.common.parser.ImplicitParser
import aoc.common.parser.ImplicitParser.given

/** `import aoc.common.parser.ParserDsl.*` for the p"..." interpolator and short names for the common primitives.
  *
  * {{{
  * p"$int:$int,$int"                    // Parser[(Int, Int, Int)]
  * p"move $int from $word".as[Move]     // Parser[Move]
  * p"[$digit]".as[Append] | p"[oct]".as(Oct)
  * }}}
  *
  * Literal text must match exactly. Every hole is a Parser; the result is the tuple of the hole values, leaving out
  * holes of type Parser[Unit].
  *
  * In a multi-line p"""...""", if every line after the first starts with `|` (after indentation), that margin is
  * stripped like stripMargin does. If any line lacks the `|`, nothing is stripped.
  */
object ParserDsl:
  extension (inline sc: StringContext)
    transparent inline def p(inline args: Any*): Parser[Any] = ${ ParserMacros.interpolate('sc, 'args) }

  def int(using Trace): Parser[Int]                      = Parser.parseInt(10)
  def long(using Trace): Parser[Long]                    = Parser.parseLong(10)
  def bigInt(using Trace): Parser[BigInt]                = Parser.parseBigInt(10)
  def digit(using Trace): Parser[Digit]                  = Parser.parseDigit
  def char(using Trace): Parser[Char]                    = Parser.parseAnyChar
  def word(using Trace): Parser[String]                  = Parser.parseWord
  def letters(using Trace): Parser[String]               = Parser.parseAlphaWord
  def line(using Trace): Parser[String]                  = Parser.parseLine
  def spaces(using Trace): Parser[Unit]                  = Parser.eatSpaces
  def lit(s: String)(using Trace): Parser[Unit]          = Parser.eatString(s)
  def rest(using Trace): Parser[String]                  = Parser.parseAnyString
  def derive[A](using t: Trace, p: Parser[A]): Parser[A] = p

  /** Int with an optional leading + or -. */
  def signed(using Trace): Parser[Int] =
    (Parser.eatString("+") *> derive[NonNegativeInt]) | Parser.parseInt(10)

  def chars[A](elem: (Char, A), others: (Char, A)*)(using Trace): Parser[A] = Parser.charMap(elem, others*)
end ParserDsl
