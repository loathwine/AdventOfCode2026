package aoc.common.parser

import scala.quoted.*

/** A location in *your* source code, captured at compile time, so parse errors can point at the parser expression that
  * failed instead of at parser internals.
  */
final case class Trace(
  path: String,
  line: Int,
  col: Int,
  endCol: Int,
  text: String,
  endLine: Int,
  /** The class and member the code is in, e.g. `aoc.day.Day12.parser`. */
  owner: String = ""
):
  /** Whether `other` lies inside this span, e.g. a hole inside the p"..." it belongs to. */
  def contains(other: Trace): Boolean =
    path == other.path && (line < other.line || (line == other.line && col <= other.col)) &&
      (endLine > other.line || (endLine == other.line && endCol >= other.endCol))

  def file: String = path.substring(path.lastIndexOf('/') + 1)

  /** Where the span ends on its first line (`endCol` is the column on `endLine`). */
  def lineEndCol: Int = if endLine > line then text.length else math.min(endCol, text.length)

  def snippet: String = if col < lineEndCol then text.substring(col, lineEndCol) else text.trim

  /** Written like a stack trace frame, `aoc.day.Day12.parser(Day12.scala:29)`, which IntelliJ's console turns into
    * a link to the line.
    */
  def frame: String = s"$owner($file:$line)"

  /** Path relative to the working directory, with line and column: clickable in most terminals. */
  def location: String =
    val cwd = sys.props.getOrElse("user.dir", "") + "/"
    s"${path.stripPrefix(cwd)}:$line:${col + 1}"
end Trace

object Trace:
  val unknown: Trace = Trace("<unknown>", 0, 0, 0, "", 0)

  /** Summoned implicitly at every call site of a method taking `(using Trace)`. */
  inline given here: Trace = ${ ParserMacros.here }
