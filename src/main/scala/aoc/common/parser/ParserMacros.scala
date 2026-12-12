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
        ${ Expr(endLine + 1) },
        ${ Expr(enclosing) }
      )
    }

  /** The outermost class and the member the macro is being expanded in, e.g. `aoc.day.Day12.parser`. */
  private def enclosing(using Quotes): String =
    import quotes.reflect.*
    def owners(s: Symbol): List[Symbol] = if s.isNoSymbol then Nil else s :: owners(s.maybeOwner)
    val chain                           = owners(Symbol.spliceOwner)
    val member                          = chain
      .find(s =>
        (s.isDefDef || s.isValDef) && !s.flags.is(Flags.Synthetic) && !s.name.exists(c => c == '$' || c == '<')
      )
      .filter(_.name != "macro")
      .fold("<init>")(_.name)
    val topClass                        = chain.filter(s => s.isClassDef && !s.flags.is(Flags.Package)).lastOption
    topClass.fold("")(_.fullName.stripSuffix("$") + ".") + member

  private val margin = "^[ \t]*\\|".r

  /** First half of p"...": the literal text between the holes, with the source position of every piece. */
  def literals(sc: Expr[StringContext])(using Quotes): Expr[Interpolator] =
    import quotes.reflect.*

    val parts = sc match
      case '{ StringContext(${ Varargs(ps) }*) } => ps.toList
      case _                                     => report.errorAndAbort("p\"...\" must be used as a string interpolator")
    val raws  = parts.map(_.valueOrAbort)

    // Strip margins only if every continuation line has one.
    val continuations = raws.flatMap(_.split("\n", -1).toList.drop(1))
    val stripMargin   = continuations.nonEmpty && continuations.forall(margin.findPrefixOf(_).isDefined)

    /** One literal per source line of the part, so that each knows its own line and column. */
    def pieces(part: Expr[String], raw: String): Expr[List[Interpolation.Segment]] =
      val pos   = part.asTerm.pos
      val lines = raw.split("\n", -1).toList
      Expr.ofList(lines.zipWithIndex.flatMap { (piece, i) =>
        val stripped = if i > 0 && stripMargin then margin.findPrefixOf(piece).fold(0)(_.length) else 0
        val rawText  = piece.drop(stripped) + (if i < lines.size - 1 then "\n" else "")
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
      })

    '{ Interpolator(${ Expr.ofList(parts.zip(raws).map(pieces)) }) }
  end literals

  /** Second half: the parsers in the holes, with their source positions. `R` is the result type `apply` declared. */
  def holes[R: Type](self: Expr[Interpolator], holeExprs: Expr[Parser[Any]]*)(using Quotes): Expr[Parser[R]] =
    import quotes.reflect.*
    val holes = holeExprs.toList.map { hole =>
      val pos   = hole.asTerm.pos
      val trace =
        make(pos.sourceFile.path, pos.sourceFile.content, pos.startLine, pos.startColumn, pos.endLine, pos.endColumn)
      '{ Interpolation.Segment.Hole($hole, $trace) }
    }
    '{ Interpolation.parser($self.literals, ${ Expr.ofList(holes) }).asInstanceOf[Parser[R]] }
end ParserMacros
