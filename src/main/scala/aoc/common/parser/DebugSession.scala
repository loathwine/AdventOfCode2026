package aoc.common.parser

import scala.collection.mutable.ArrayBuffer

/** What `.debug` records: the parse as a tree of steps. One session per call to `parse`; it stays empty (and costs
  * nothing) unless a `.debug` parser runs.
  *
  * This is the one deliberately mutable corner of the parser, like a logger: parsers stay pure functions and only
  * report here what they did.
  */
private[parser] final class DebugSession:
  import DebugSession.*

  val roots: ArrayBuffer[Node] = ArrayBuffer.empty
  private var open: List[Node] = Nil
  private var count            = 0
  private var skipped          = 0 // groups entered after the limit was reached

  def isEmpty: Boolean   = roots.isEmpty
  def truncated: Boolean = count >= maxNodes

  private def add(node: Node): Unit =
    count += 1
    open.headOption.fold(roots)(_.children) += node

  def leaf(label: String, ok: Boolean, start: Int, end: Int, trace: Trace): Unit =
    if !truncated then
      val node = Node(Kind.Leaf, label, trace, start)
      node.ok = ok
      node.end = end
      add(node)

  def enter(kind: Kind, label: String, trace: Trace, start: Int): Unit =
    if truncated then skipped += 1
    else
      val node = Node(kind, label, trace, start)
      add(node)
      open = node :: open

  def leave(ok: Boolean, end: Int, value: => String): Unit =
    if skipped > 0 then skipped -= 1
    else
      open.headOption.foreach { node =>
        node.ok = ok
        node.end = end
        if ok && node.kind.hasValue then node.value = value.take(maxValueLength)
        open = open.tail
      }
end DebugSession

private[parser] object DebugSession:
  private val maxNodes       = 400000
  private val maxValueLength = 2000

  enum Kind(val hasValue: Boolean):
    /** A primitive or a literal. */
    case Leaf extends Kind(false)

    /** A parser in a p"..." hole. */
    case Hole extends Kind(true)

    /** The parser `.debug` was called on. */
    case Root extends Kind(true)

    /** A repetition (`many`, `sepBy`, `lines`); its children are the elements. */
    case Repeat extends Kind(false)

    /** One element of a repetition, including its separator. */
    case Element extends Kind(false)

    /** Alternatives (`|`, `orElse`, `option`): the children are what was tried, in order. */
    case Choice extends Kind(false)

  final class Node(val kind: Kind, val label: String, val trace: Trace, val start: Int):
    var ok: Boolean                 = false
    var end: Int                    = start
    var value: String               = ""
    val children: ArrayBuffer[Node] = ArrayBuffer.empty
end DebugSession
