package aoc.common.parser

import scala.util.control.NoStackTrace

/** Thrown by `unsafeParse`. The message shows the input and the parser source code, each with a caret. */
final class ParseError(val input: String, val failure: Failure, val startedAt: Trace)
    extends RuntimeException
    with NoStackTrace:
  import ParseError.*

  override def getMessage: String = render()

  /** `showStart = false` leaves out the "parse started at" line, for callers that always parse from one place. */
  def render(showStart: Boolean = true): String =
    val pos         = math.max(failure.pos, 0)
    val (line, col) = lineCol(input, pos)
    val found       = if pos >= input.length then "end of input" else show(input(pos).toString)
    val expected    = oneOf(failure.labels)
    List(
      s"Parse error at input line $line, column $col: expected $expected but found $found\n",
      inputExcerpt(input, line, col, s"expected $expected"),
      sourceExcerpts(failure.expected)
    ).concat(Option.when(showStart)(s"parse started at ${startedAt.frame}\n")).mkString("\n")

object ParseError:
  private val maxWidth        = 110
  private val maxAlternatives = 6

  private def red(s: String)    = s"${Console.RED}$s${Console.RESET}"
  private def gutter(line: Int) = f"$line%5d | "
  private val emptyGutter       = "      | "

  /** The failing input line and the one before it, with a caret. Long lines are cut to a window around the caret. */
  private def inputExcerpt(input: String, line: Int, col: Int, message: String): String =
    val lines                     = input.linesWithSeparators.map(_.stripLineEnd).toVector
    val current                   = lines.lift(line - 1).getOrElse("")
    val from                      = if current.length <= maxWidth then 0 else math.max(0, col - 1 - maxWidth * 2 / 3)
    def window(s: String): String =
      (if from > 0 then "…" else "") + s.slice(from, from + maxWidth) + (if s.length > from + maxWidth then "…" else "")
    val caretAt                   = col - 1 - from + (if from > 0 then 1 else 0)
    val previous                  = Option.when(line > 1)(gutter(line - 1) + window(lines(line - 2)))
    (previous.toList ++ List(gutter(line) + window(current), emptyGutter + " " * caretAt + red(s"^ $message")))
      .map(_ + "\n")
      .mkString

  /** One block per distinct parser expression that could have continued at the failure position. */
  private def sourceExcerpts(expected: List[Expectation]): String =
    val alternatives = expected.groupBy(e => (e.trace.location, e.frames.map(_.location))).values.toList
    val shown        = alternatives.sortBy(group => expected.indexOf(group.head)).take(maxAlternatives).map { group =>
      val labels = oneOf(group.map(_.label).distinct)
      callStack(group.head).zipWithIndex.map { case ((site, isHole), i) =>
        val hole = if isHole then s"$$${site.snippet} " else ""
        val head =
          if i == 0 then s"$labels is expected ${if isHole then "by " else ""}${hole}at ${site.frame}"
          else s"  used as ${hole}at ${site.frame}"
        s"$head\n${sourceLine(site)}"
      }.mkString
    }
    val more         = Option.when(alternatives.size > maxAlternatives)(
      s"… and ${alternatives.size - maxAlternatives} more alternatives\n"
    )
    (shown ++ more).mkString("\n")

  /** The parser expression followed by the holes it was used in, each tagged with whether it is a hole. */
  private def callStack(e: Expectation): List[(Trace, Boolean)] =
    // A parser created inside a p"..." only knows the position of the whole p"...": then the hole is more precise.
    val leaf = Option.unless(e.frames.headOption.exists(e.trace.contains))(e.trace -> false)
    leaf.toList ++ e.frames.map(_ -> true)

  private def sourceLine(t: Trace): String =
    if t eq Trace.unknown then ""
    else s"${gutter(t.line)}${t.text}\n$emptyGutter${" " * t.col}${red("^" * math.max(1, t.lineEndCol - t.col))}\n"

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
