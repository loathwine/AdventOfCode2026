package aoc.common

import scala.math.Fractional.Implicits.*

object LinearAlgebra:

  // E.g. 5x - 3y = 5 would be represented as coeffs=Map(x -> 5, y -> -3), rhs=5
  final case class Equation[V, A](coeffs: Map[V, A], rhs: A)

  // Affine means linear plus a constant. E.g. 5 + 2x + 3y
  final case class Affine[V, A] private (constant: A, terms: Map[V, A]):

    def value: Option[A] = Option.when(terms.isEmpty)(constant)

    def +(that: Affine[V, A])(using num: Fractional[A]): Affine[V, A] =
      val merged = that.terms.foldLeft(terms):
        case (acc, (v, c)) => acc.updatedWith(v)(old => Some(old.fold(c)(_ + c)).filterNot(isZero))
      new Affine(constant + that.constant, merged)

    def *(k: A)(using Fractional[A]): Affine[V, A] =
      Affine.of(constant * k, terms.view.mapValues(_ * k).toMap)

    def -(v: V): Affine[V, A] = new Affine(constant, terms - v)

    // Replaces every variable that `known` has an expression for with that expression.
    def substitute(known: Map[V, Affine[V, A]])(using Fractional[A]): Affine[V, A] =
      terms.foldLeft(Affine.constant[V, A](constant)):
        case (acc, (v, c)) => acc + known.get(v).fold(Affine.variable(v, c))(_ * c)
  end Affine

  object Affine:
    def of[V, A: Fractional](constant: A, terms: Map[V, A]): Affine[V, A] =
      new Affine(constant, terms.filterNot((_, c) => isZero(c)))

    def constant[V, A](a: A): Affine[V, A] = new Affine(a, Map.empty)

    def variable[V, A: Fractional](v: V, coeff: A): Affine[V, A] =
      Affine.of(summon[Fractional[A]].zero, Map(v -> coeff))

  private def isZero[A](a: A)(using num: Fractional[A]): Boolean = num.equiv(a, num.zero)

  /**
   Returns None if equations contradict each other.
   A determined variable has empty terms. E.g. A = 5.
   An undetermined one has leftover free variables. E.g. A = 5 + 2B.
   A free variable is absent.

   A free variable can take any value. E.g. equation A = B. 5 = 5, 13 = 13, whatever works as long as they are the same.
   Then arbitrarily A is undetermined and depend on B, and B is a free variable.
   */
  def gaussJordan[V, A: Fractional](equations: Iterable[Equation[V, A]]): Option[Map[V, Affine[V, A]]] =
    equations.foldLeft(Option(Map.empty[V, Affine[V, A]])): (solved, equation) =>
      solved.flatMap(addEquation(_, equation))

  /** Keeps the invariant that no expression in `solved` mentions a variable that is itself a key of `solved`. */
  private def addEquation[V, A](solved: Map[V, Affine[V, A]], equation: Equation[V, A])(using
    num: Fractional[A]
  ): Option[Map[V, Affine[V, A]]] =
    // The equation as "residual = 0", with everything already solved substituted away.
    val residual = Affine.of(-equation.rhs, equation.coeffs).substitute(solved)
    residual.terms.headOption match
      case None             => Option.when(isZero(residual.constant))(solved) // 0 = 0 is redundant, 0 = k contradicts
      case Some((pivot, c)) =>
        // c · pivot + rest = 0  =>  pivot = rest · (-1 / c)
        val expression = (residual - pivot) * (-num.one / c)
        val single     = Map(pivot -> expression)
        Some(solved.view.mapValues(_.substitute(single)).toMap + (pivot -> expression))
end LinearAlgebra
