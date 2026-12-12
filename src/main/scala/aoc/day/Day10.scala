package aoc.day

import zio.*

import aoc.common.{GraphUtil, Util}
import aoc.common.Input.InputString
import aoc.common.Vector.{Dir, Pos}
import aoc.common.parser.{ImplicitParser, Parser}
import aoc.common.parser.ImplicitParser.{*, given}
import aoc.day.DayCase.{Puzzle, Test}

object Day10 extends Day:
  type P1 = Long
  type P2 = Int
  type P  = Problem

  enum Tile:
    case Robot
    case Shelter
    case Path

  object Tile:
    given Parser[Tile] = Parser.charMap(
      '@' -> Robot,
      'S' -> Shelter,
      '.' -> Path
    )
  import Tile.*

  case class Region(robots: Set[Pos], shelters: Set[Pos], paths: Set[Pos]):
    def fewestInstr: Int =
      robots.iterator
        .flatMap(robot =>
          GraphUtil
            .bfs(robot, p => Dir.all4Dirs.map(p + _).filter(paths.contains))
            .zipWithIndex
            .collectFirst {
              case (frontier, jumps) if frontier.exists(shelters.contains) => jumps
            }
        )
        .sum

  object Region:

    given Parser[Region] = Util
      .mapParser(ImplicitParser[Tile], Some(Parser.parseChar('#')))
      .map(m =>
        Region(
          robots = m.filter(_._2 == Robot).keySet,
          shelters = m.filter(_._2 == Shelter).keySet,
          paths = m.keySet
        )
      )

  case class Problem(regions: List[Region])

  object Problem:
    given Parser[Problem] = Parser.separatedBy("\n\n")(ImplicitParser[Region]).map(Problem.apply)

  def part1(problem: P): P1 =
    problem.regions.map(_.fewestInstr).map(_.toLong).product

  def part2(problem: P): P2 =
    ???

  val parser = ImplicitParser[Problem]

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example",
      InputString.trimmed("""###################
                            |#@#...#@....#@....#
                            |#.#.#.#.###.#.#####
                            |#...#.#.#.#.#.#...#
                            |#.#####.#.#.#.#.#.#
                            |#....S#...#S#...#S#
                            |###################
                            |
                            |#########################
                            |#@..#.#@....#@..#.#@....#
                            |#.###.#.#####.#.#.#####.#
                            |#.....#.#...#.#.#.#.#...#
                            |#####.#.#.###.###.#.#.###
                            |#....S#....S#....S#....S#
                            |#########################
                            |
                            |#########################
                            |#@..#...#@....#.#@......#
                            |#.#.#.#.#.#####.#.#.#####
                            |#.#...#.#.#.....#.#.....#
                            |#.#######.#.###.#.#####.#
                            |#...#...#.#...#.#.#...#.#
                            |#.#.#.###.###.#.#.###.#.#
                            |#.#....S#.....#S#...#..S#
                            |#########################""".stripMargin),
      48384
    ),
    Puzzle(puzzleInput, 27845836800L)
  )
end Day10
