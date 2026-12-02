package aoc.common

import zio.{durationInt, Scope, ZIO}

import java.io.IOException
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.file.{Files, Path, Paths}
import java.time.{Instant, ZonedDateTime, ZoneId, ZoneOffset}

import aoc.common.Input
import aoc.common.Input.{AocInput, InputString, ResourceInput}
import scala.io.Source

sealed trait Input:

  def getInput: ZIO[Scope, IOException, String] = this match
    case InputString(value)  => ZIO.succeed(value)
    case ResourceInput(path) =>
      ZIO
        .acquireRelease(ZIO.attempt(Source.fromFile(s"${Input.resourceDir}/$path")))(s => ZIO.attempt(s.close()).orDie)
        .map(_.getLines().mkString("\n"))
        .refineToOrDie[IOException]
    case AocInput(day, year) =>
      val file = ResourceInput(s"day${day}puzzle.txt")
      val path = Paths.get(Input.resourceDir, file.value)
      ZIO.unless(Files.exists(path))(Input.download(day, year, path)) *> file.getInput

object Input:
  val year        = 2026
  val resourceDir = "src/main/resources"

  case class InputString(value: String) extends Input
  object InputString:
    def trimmed(value: String) = InputString(value.split("\n").map(_.trim()).mkString("\n"))

  case class ResourceInput(value: String) extends Input

  case class AocInput(day: Int, year: Int = Input.year) extends Input

  private val sessionFile = Paths.get(".aoc-session")

  private val session: ZIO[Any, IOException, String] =
    ZIO
      .attemptBlockingIO {
        sys.env
          .get("AOC_SESSION")
          .orElse(Option.when(Files.exists(sessionFile))(Files.readString(sessionFile)))
          .map(_.trim.stripPrefix("session="))
          .filter(_.nonEmpty)
      }
      .someOrFail(
        IOException(
          "No Advent of Code session cookie. Log in at https://adventofcode.com, copy the value of the 'session' " +
            "cookie (browser dev tools > Storage/Application > Cookies) and put it in .aoc-session or env AOC_SESSION."
        )
      )

  private val userAgent       = "github.com/loathwine/AdventOfCode2026 by loathwine@pm.me"
  private val throttle        = 15.minutes
  private val lastRequestFile = Paths.get(".aoc-last-request")

  private def unlockTime(day: Int, year: Int): ZonedDateTime =
    ZonedDateTime.of(year, 12, day, 0, 0, 0, 0, ZoneOffset.ofHours(-5)) // midnight US Eastern (EST)

  private def checkUnlocked(day: Int, year: Int): ZIO[Any, IOException, Unit] =
    val unlock = unlockTime(day, year)
    ZIO
      .fail(
        IOException(
          s"Day $day $year unlocks at ${unlock.withZoneSameInstant(ZoneId.systemDefault).toLocalDateTime}, not requesting it yet."
        )
      )
      .when(Instant.now.isBefore(unlock.toInstant))
      .unit

  /** Allows at most one request per `throttle`, counting failed requests too. */
  private val checkThrottle: ZIO[Any, IOException, Unit] =
    ZIO.attemptBlockingIO {
      if Files.exists(lastRequestFile) then
        val allowedAt = Files.getLastModifiedTime(lastRequestFile).toInstant.plus(throttle)
        if Instant.now.isBefore(allowedAt) then
          throw IOException(
            s"Throttled: last request to adventofcode.com was less than ${throttle.toMinutes} min ago. " +
              s"Next request allowed at ${allowedAt.atZone(ZoneId.systemDefault).toLocalTime.withNano(0)}."
          )
      Files.writeString(lastRequestFile, Instant.now.toString)
    }.unit

  private def download(day: Int, year: Int, target: Path): ZIO[Any, IOException, Unit] =
    for
      token    <- session
      _        <- checkUnlocked(day, year)
      _        <- checkThrottle
      url       = s"https://adventofcode.com/$year/day/$day/input"
      _        <- ZIO.logInfo(s"Downloading $url")
      response <- ZIO.attemptBlockingIO {
                    val request = HttpRequest
                      .newBuilder(URI.create(url))
                      .header("Cookie", s"session=$token")
                      .header("User-Agent", userAgent)
                      .GET()
                      .build()
                    HttpClient.newHttpClient().send(request, HttpResponse.BodyHandlers.ofString())
                  }
      _        <- ZIO.unless(response.statusCode == 200)(
                    ZIO.fail(
                      IOException(
                        s"Fetching $url failed with HTTP ${response.statusCode}: ${response.body.take(200).trim}" +
                          (if response.statusCode == 404 then " (puzzle not unlocked yet?)"
                           else if response.statusCode == 400 then " (session cookie expired or wrong?)"
                           else "")
                      )
                    )
                  )
      _        <- ZIO.attemptBlockingIO {
                    Files.createDirectories(target.getParent)
                    Files.writeString(target, response.body)
                  }
    yield ()
end Input
