package aoc.common.parser

import scala.quoted.*

/** Compile-time parts of the parser: source locations ([[Trace]]) and the p"..." interpolator.
  *
  * Kept in one object in one file on purpose: macro implementations calling each other across files confuse
  * incremental compilation.
  */
object ParserMacros:
  def here(using Quotes): Expr[Trace] =
    import quotes.reflect.*
    val pos      = Position.ofMacroExpansion
    val content  = pos.sourceFile.content
    // An implicitly summoned Trace only knows the point where the call ends, so find where that expression starts.
    val startCol =
      if pos.start != pos.end then pos.startColumn
      else
        content
          .flatMap(_.linesIterator.drop(pos.startLine).nextOption())
          .fold(pos.startColumn)(expressionStart(_, pos.startColumn))
    make(pos.sourceFile.path, content, pos.startLine, startCol, pos.endLine, pos.endColumn)

  /** Scans backwards from the end of an expression like `Parser.foo(1)[A]("x")` to its start (same line only). */
  private[parser] def expressionStart(text: String, end: Int): Int =
    def isIdent(c: Char)  = c.isLetterOrDigit || c == '_'
    def loop(i: Int): Int =
      if i <= 0 || i > text.length then math.max(i, 0)
      else
        text(i - 1) match
          case c @ (')' | ']' | '}') =>
            val open  = if c == ')' then '(' else if c == ']' then '[' else '{'
            var depth = 0
            var j     = i
            var found = -1
            while found < 0 && j > 0 do
              j -= 1
              if text(j) == c then depth += 1
              else if text(j) == open then
                depth -= 1
                if depth == 0 then found = j
            if found < 0 then i else loop(found)
          case '"'                   =>
            val j = text.lastIndexOf('"', i - 2)
            if j < 0 then i else loop(j)
          case c if isIdent(c)       =>
            var j = i
            while j > 0 && isIdent(text(j - 1)) do j -= 1
            if j > 0 && text(j - 1) == '.' then loop(j - 1) else j
          case _                     => i
    loop(end)
  end expressionStart

  /** Lines are 0-based here and 1-based in the resulting [[Trace]]. */
  def make(path: String, content: Option[String], line: Int, col: Int, endLine: Int, endCol: Int)(using
    Quotes
  ): Expr[Trace] =
    val text = content.flatMap(_.linesIterator.drop(line).nextOption()).getOrElse("")
    '{
      Trace(
        ${ Expr(path) },
        ${ Expr(line + 1) },
        ${ Expr(col) },
        ${ Expr(endCol) },
        ${ Expr(text) },
        ${ Expr(endLine + 1) }
      )
    }

  private val margin = "^[ \t]*\\|".r

  def interpolate(sc: Expr[StringContext], args: Expr[Seq[Any]])(using Quotes): Expr[Parser[Any]] =
    import quotes.reflect.*

    val parts = sc match
      case '{ StringContext(${ Varargs(ps) }*) } => ps.toList
      case _                                     => report.errorAndAbort("p\"...\" must be used as a string interpolator")
    val holes = args match
      case Varargs(as) => as.toList
      case _           => report.errorAndAbort("p\"...\" must be used as a string interpolator")

    val raws = parts.map(_.valueOrAbort)

    // Strip margins only if every continuation line has one.
    val continuations = raws.flatMap(_.split("\n", -1).toList.drop(1))
    val stripMargin   = continuations.nonEmpty && continuations.forall(margin.findPrefixOf(_).isDefined)

    def literals(part: Expr[String], raw: String): List[Expr[Interpolation.Segment]] =
      val pos    = part.asTerm.pos
      val pieces = raw.split("\n", -1).toList
      pieces.zipWithIndex.flatMap { (piece, i) =>
        val stripped = if i > 0 && stripMargin then margin.findPrefixOf(piece).fold(0)(_.length) else 0
        val rawText  = piece.drop(stripped) + (if i < pieces.size - 1 then "\n" else "")
        val col      = (if i == 0 then pos.startColumn else 0) + stripped
        val line     = pos.startLine + i
        val text     =
          try StringContext.processEscapes(rawText)
          catch case e: Exception => report.errorAndAbort(s"invalid escape in p\"...\": ${e.getMessage}", pos)
        Option.when(text.nonEmpty) {
          val trace =
            make(pos.sourceFile.path, pos.sourceFile.content, line, col, line, col + rawText.stripSuffix("\n").length)
          '{ Interpolation.Segment.Lit(${ Expr(text) }, ${ Expr(rawText) }, $trace) }
        }
      }

    val parserClass = TypeRepr.of[Parser[Any]].typeSymbol

    val holeInfo: List[(Expr[Interpolation.Segment], Option[TypeRepr])] = holes.map { hole =>
      val term  = hole.asTerm
      val tpe   = term.tpe.widen
      if !(tpe <:< TypeRepr.of[Parser[Any]]) then
        report.errorAndAbort(s"holes in p\"...\" must be Parsers, but this is a ${tpe.show}", term.pos)
      val elem  = tpe.baseType(parserClass).typeArgs.head
      val keep  = !(elem =:= TypeRepr.of[Unit])
      val pos   = term.pos
      val trace =
        make(pos.sourceFile.path, pos.sourceFile.content, pos.startLine, pos.startColumn, pos.endLine, pos.endColumn)
      (
        '{ Interpolation.Segment.Hole(${ hole.asExprOf[Parser[Any]] }, ${ Expr(keep) }, $trace) },
        Option.when(keep)(elem)
      )
    }

    // part0 hole0 part1 hole1 ... partN
    val segments = parts.zip(raws).zipAll(holeInfo.map(h => Some(h._1)), null, None).flatMap {
      case ((part, raw), hole) => literals(part, raw) ++ hole
    }

    val kept   = holeInfo.flatMap(_._2)
    val result = kept match
      case Nil                     => TypeRepr.of[Unit]
      case one :: Nil              => one
      case many if many.size <= 22 => defn.TupleClass(many.size).typeRef.appliedTo(many)
      case many                    => report.errorAndAbort(s"too many holes in p\"...\" (${many.size}, max is 22)")

    result.asType match
      case '[t] => '{ Interpolation.parser(${ Expr.ofList(segments) }).asInstanceOf[Parser[t]] }
  end interpolate
end ParserMacros
