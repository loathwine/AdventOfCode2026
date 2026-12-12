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

/** The input, plus the debugger when running inside `.debug`. */
private[parser] final case class Env(text: String, debugger: Option[Debugger] = None, depth: Int = 0):
  import Console.{GREEN, RED, RESET}

  /** How many characters of `literal` are found at `pos`. */
  def matching(pos: Int, literal: String): Int =
    literal.indices.find(i => pos + i >= text.length || text(pos + i) != literal(i)).getOrElse(literal.length)

  def fail(pos: Int, label: String, trace: Trace): Res[Nothing] =
    log(pos, s"$RED✗$RESET expected $label", trace)
    Res.Fail(Failure(pos, label, trace))

  def ok[A](pos: Int, what: String, value: A, next: Int, trace: Trace): Res[A] =
    log(pos, s"$GREEN✔$RESET $what", trace)
    Res.Ok(value, next)

  /** Runs a named parser, printing when it is entered and how it ended. */
  def named[A](pos: Int, name: => String, trace: Trace)(run: Env => Res[A]): Res[A] =
    if debugger.isEmpty then run(this)
    else
      log(pos, s"▶ $name", trace)
      val res = run(copy(depth = depth + 1))
      res match
        case Res.Ok(a, next, _) => log(next, s"$GREEN✔$RESET $name = $a", Trace.unknown)
        case Res.Fail(_)        => log(pos, s"$RED✗$RESET $name", Trace.unknown)
      res

  def log(pos: Int, message: => String, trace: Trace): Unit =
    debugger.foreach(_.step(ParseError.lineCol(text, pos), "│ " * depth + message, text.slice(pos, pos + 24), trace))
end Env

/** Prints the steps of a parser; with `stepping` it waits for Enter after each one. */
private[parser] final class Debugger(private var stepping: Boolean):
  import Console.{BLUE, RESET}

  def step(lineCol: (Int, Int), message: String, upcoming: String, trace: Trace): Unit =
    val (line, col) = lineCol
    val source      = if trace eq Trace.unknown then "" else s"  (${trace.file}:${trace.line})"
    println(f"$BLUE$line%4d:$col%-4d$RESET $message  ${BLUE}at ${ParseError.show(upcoming)}$source$RESET")
    // readLine gives null when there is no stdin; "c" means continue without stepping.
    if stepping && Option(scala.io.StdIn.readLine()).forall(_ == "c") then stepping = false
