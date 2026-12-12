package aoc.common.parser

import neotype.WrappedType

object ImplicitParser:
  def apply[A](using p: Parser[A]): Parser[A] = p

  // These take a Trace so that errors point at the place where the parser was summoned.
  given stringParser(using Trace): Parser[String] = Parser.parseAnyString
  given intParser(using Trace): Parser[Int]       = Parser.parseInt(10)
  given charParser(using Trace): Parser[Char]     = Parser.parseAnyChar
  given bigIntParser(using Trace): Parser[BigInt] = Parser.parseBigInt(10)
  given longParser(using Trace): Parser[Long]     = Parser.parseLong(10)

  given parser[A, B](using nt: WrappedType[A, B], parseA: Parser[A], t: Trace): Parser[B] =
    parseA.emap(a => nt.make(a).left.map(msg => s"valid value: $msg (got $a)"))
