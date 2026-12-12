package aoc.common.parser

import zio.prelude.{NonEmptyList, NonEmptyMap}

import aoc.common.parser.Parser
import neotype.WrappedType
import neotype.common.PositiveInt
import scala.language.implicitConversions
import scala.util.Try

object ImplicitParser:
  def apply[A](using p: Parser[A]): Parser[A]                    = p
  def parse[A](using p: Parser[A]): Parser[A]                    = p
  def unsafeParse[A](s: String)(using p: Parser[A], t: Trace): A = p.unsafeParse(s)

  // These take a Trace so that errors point at the place where the parser was summoned.
  given stringParser(using Trace): Parser[String]           = Parser.parseAnyString
  given intParser(using Trace): Parser[Int]                 = Parser.parseInt(10)
  given charParser(using Trace): Parser[Char]               = Parser.parseAnyChar
  given positiveIntParser(using Trace): Parser[PositiveInt] = Parser.parsePositiveIntTyped(10)
  given bigIntParser(using Trace): Parser[BigInt]           = Parser.parseBigInt(10)
  given longParser(using Trace): Parser[Long]               = Parser.parseLong(10)

  given parser[A, B](using nt: WrappedType[A, B], parseA: Parser[A], t: Trace): Parser[B] =
    parseA.emap(a => nt.make(a).left.map(msg => s"a valid value ($msg) instead of $a"))
