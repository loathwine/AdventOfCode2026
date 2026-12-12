package aoc.day

import zio.{Cause, Scope, Task, ZIO, ZIOAppArgs, ZIOAppDefault}
import zio.Console.printLine

import aoc.common.{Input, Tabulator}
import aoc.common.Util.normalizeNewLine
import aoc.common.parser.Parser
import aoc.day.Day.{dayString, DayCaseSummary}
import aoc.day.DayCase

trait Day extends ZIOAppDefault:
  type P1
  type P2

  /** The parsed puzzle input, shared by both parts. Use String and `rest` to get the raw input. */
  type P

  def parser: Parser[P]

  def part1(problem: P): P1

  def part2(problem: P): P2

  def cases: List[DayCase[P1, P2]]

  /** Day number from object name, e.g. Day7 -> 7. */
  lazy val dayNumber: Int =
    val name = getClass.getSimpleName.stripSuffix("$")
    name
      .stripPrefix("Day")
      .toIntOption
      .getOrElse(
        throw IllegalStateException(s"Can't infer day number from '$name', name it DayN or use Input.AocInput(n)")
      )

  /** Your personal puzzle input for this day, downloaded from adventofcode.com on first use. */
  def puzzleInput: Input = Input.AocInput(dayNumber)

  /** Parses each case once, then runs both parts on the result. */
  def logic: ZIO[Scope, Throwable, Unit] =
    ZIO.foreachDiscard(cases) { dayCase =>
      for
        _             <- printLine(s"${dayCase.style}----- ${dayCase.name} -----${Console.RESET}")
        in            <- dayCase.input.getInput.map(normalizeNewLine)
        (dur, parsed) <- ZIO.attempt(parser.parse(in)).timed
        parse          = DayCaseSummary("Parse", if parsed.isRight then "" else "Error", s"${dur.toMillis} ms", None)
        parts         <- parsed match
                           case Left(error)    =>
                             printLine(error.render).as(Nil)
                           case Right(problem) =>
                             for
                               s1 <- dayString("Part1", ZIO.attempt(part1(problem)), dayCase.expectedOutputPart1)
                               s2 <- dayString("Part2", ZIO.attempt(part2(problem)), dayCase.expectedOutputPart2)
                             yield List(s1, s2)
        header         = List("Part", "Answer", "Duration", "Verdict")
        _             <- printLine(Tabulator.formatTable(header :: (parse :: parts).map(_.toList)))
      yield ()
    }

  override def run: ZIO[ZIOAppArgs & Scope, Any, Any] = logic
end Day

object Day:

  case class DayCaseSummary(part: String, answer: String, duration: String, verdict: Option[String]):
    def toList: List[String] = List(part, answer, duration, verdict.getOrElse(""))

  def dayString[P](part: String, zio: Task[P], maybeExpected: Option[P]): Task[DayCaseSummary] =
    zio.timed.either.flatMap {
      case Left(_: NotImplementedError) => ZIO.succeed(DayCaseSummary(part, "Not implemented", "", None))
      case Left(t)                      =>
        ZIO.logWarningCause(s"Error", Cause.fail(t)).as(DayCaseSummary(part, "Error", "", None))
      case Right((dur, answer))         =>
        val verdict: Option[String] = maybeExpected.map { expected =>
          if answer == expected then "CORRECT"
          else s"WRONG Expected $expected"
        }
        ZIO.succeed(
          DayCaseSummary(
            part,
            answer.toString,
            s"${dur.toMillis.toString} ms",
            verdict
          )
        )
    }

  implicit class TestIOOps[A](zio: Task[A]):

    def catchNotImplemented: ZIO[Any, Throwable, String] =
      zio.map(_.toString).catchSome { case _: NotImplementedError =>
        ZIO.succeed("Not implemented.")
      }
end Day
