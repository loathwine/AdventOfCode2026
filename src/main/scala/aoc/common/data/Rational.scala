package aoc.common.data

/** An exact fraction, always in lowest terms (e.g. 2/1 instead of 4/2) and with a positive denominator. */
final case class Rational private (numerator: BigInt, denominator: BigInt):
  def +(that: Rational): Rational =
    Rational(numerator * that.denominator + that.numerator * denominator, denominator * that.denominator)
  def -(that: Rational): Rational = this + -that
  def *(that: Rational): Rational = Rational(numerator * that.numerator, denominator * that.denominator)
  def /(that: Rational): Rational = Rational(numerator * that.denominator, denominator * that.numerator)
  def unary_- : Rational          = new Rational(-numerator, denominator)

  def isWhole: Boolean        = denominator == 1
  def toWhole: Option[BigInt] = Option.when(isWhole)(numerator)
  def toDouble: Double        = (BigDecimal(numerator) / BigDecimal(denominator)).toDouble

  override def toString: String = if isWhole then numerator.toString else s"$numerator/$denominator"
end Rational

object Rational:
  val zero: Rational = Rational(0)
  val one: Rational  = Rational(1)

  def apply(numerator: BigInt, denominator: BigInt = 1): Rational =
    if denominator == 0 then throw new ArithmeticException("Rational with denominator 0")
    val divisor = numerator.gcd(denominator) * denominator.signum
    new Rational(numerator / divisor, denominator / divisor)

  given Fractional[Rational] with
    def plus(x: Rational, y: Rational): Rational  = x + y
    def minus(x: Rational, y: Rational): Rational = x - y
    def times(x: Rational, y: Rational): Rational = x * y
    def div(x: Rational, y: Rational): Rational   = x / y
    def negate(x: Rational): Rational             = -x
    def fromInt(x: Int): Rational                 = Rational(x)
    def compare(x: Rational, y: Rational): Int    = (x.numerator * y.denominator).compare(y.numerator * x.denominator)
    def toInt(x: Rational): Int                   = (x.numerator / x.denominator).toInt
    def toLong(x: Rational): Long                 = (x.numerator / x.denominator).toLong
    def toFloat(x: Rational): Float               = x.toDouble.toFloat
    def toDouble(x: Rational): Double             = x.toDouble

    def parseString(str: String): Option[Rational] =
      str.split('/') match
        case Array(n)    => n.trim.toIntOption.map(Rational(_))
        case Array(n, d) =>
          for
            num <- n.trim.toIntOption
            den <- d.trim.toIntOption
            if den != 0
          yield Rational(num, den)
        case _           => None
  end given
end Rational
