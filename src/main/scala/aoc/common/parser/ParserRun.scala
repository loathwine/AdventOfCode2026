package aoc.common.parser

// What a parser run is made of. A parser is a pure function (Env, offset) => Res; nothing here is mutable except the
// "keep stepping" flag of the debugger.

/** `label` was expected by the parser written at `trace`. `frames` are the p"..." holes that parser was running in,
  * innermost first: the parser's own little call stack.
  */
final case class Expectation(label: String, trace: Trace, frames: List[Trace] = Nil)

/** Everything that was expected at the furthest position a run got to.
  *
  * Failures form a monoid: combining two keeps the one that got further into the input, and merges them on a tie. That
  * one rule is how alternatives, optional parts and repetitions all end up reporting the most relevant error.
  */
final case class Failure(pos: Int, expected: List[Expectation]):
  def ++(that: Failure): Failure =
    if pos > that.pos then this
    else if pos < that.pos then that
    else Failure(pos, expected ++ that.expected)

  /** Records that these expectations arose inside the hole at `hole`. */
  def inside(hole: Trace): Failure = copy(expected = expected.map(e => e.copy(frames = e.frames :+ hole)))

  /** Moves the failure, for parsers that ran on a piece of text starting at offset `by`. */
  def shift(by: Int): Failure = if this eq Failure.none then this else copy(pos = pos + by)

  def labels: List[String] = expected.map(_.label).distinct

object Failure:
  val none: Failure = Failure(-1, Nil)

  def apply(pos: Int, label: String, trace: Trace): Failure = Failure(pos, List(Expectation(label, trace)))

/** Result of running a parser at some offset. */
private[parser] enum Res[+A]:
  /** `hints` are the failures of paths that were tried and abandoned on the way here (an alternative that did not
    * match, the element that ended a repetition). They become the error if everything after this fails earlier.
    */
  case Ok(value: A, next: Int, hints: Failure = Failure.none)
  case Fail(failure: Failure) extends Res[Nothing]

  def map[B](f: A => B): Res[B] = this match
    case Ok(a, next, hints) => Ok(f(a), next, hints)
    case fail: Fail         => fail

  def mapFailure(f: Failure => Failure): Res[A] = this match
    case Ok(a, next, hints) => Ok(a, next, f(hints))
    case Fail(failure)      => Fail(f(failure))

  /** Remembers failures from before this result. */
  def withHints(earlier: Failure): Res[A] = if earlier eq Failure.none then this else mapFailure(earlier ++ _)

/** The input, plus where to report steps when running inside `.debug`.
  *
  * `origin` is where `text` starts in the original input: it is non-zero for parsers run on a piece of it (feedInto).
  */
private[parser] final case class Env(
  text: String,
  session: DebugSession = DebugSession(),
  origin: Int = 0,
  recording: Boolean = false
):
  import DebugSession.Kind

  /** How many characters of `literal` are found at `pos`. */
  def matching(pos: Int, literal: String): Int =
    literal.indices.find(i => pos + i >= text.length || text(pos + i) != literal(i)).getOrElse(literal.length)

  def fail(pos: Int, label: String, trace: Trace): Res[Nothing] =
    if recording then session.leaf(s"expected $label", ok = false, origin + pos, origin + pos, trace)
    Res.Fail(Failure(pos, label, trace))

  def ok[A](pos: Int, label: String, value: A, next: Int, trace: Trace): Res[A] =
    if recording then session.leaf(label, ok = true, origin + pos, origin + next, trace)
    Res.Ok(value, next)

  /** Runs `run` as one step of the debug tree: everything it reports becomes a child of this step. */
  def group[A](kind: Kind, pos: Int, label: => String, trace: Trace = Trace.unknown)(run: => Res[A]): Res[A] =
    if !recording then run
    else
      session.enter(kind, label, trace, origin + pos)
      val res = run
      res match
        case Res.Ok(a, next, _) => session.leave(ok = true, origin + next, String.valueOf(a))
        case Res.Fail(failure)  => session.leave(ok = false, origin + math.max(failure.pos, pos), "")
      res
end Env
