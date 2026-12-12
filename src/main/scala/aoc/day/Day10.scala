package aoc.day

import zio.*

import aoc.common.GraphUtil
import aoc.common.Input.InputString
import aoc.common.Util.grid
import aoc.common.Vector.{Dir, Pos}
import aoc.common.parser.Parser
import aoc.common.parser.ParserDsl.*
import aoc.day.DayCase.{Puzzle, Test}

object Day10 extends Day:
  type P1 = Long
  type P2 = Int
  type P  = Problem

  enum Tile:
    case Robot
    case Shelter
    case Path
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

  case class Problem(regions: List[Region])

  def part1(problem: P): P1 =
    problem.regions.map(_.fewestInstr).map(_.toLong).product

  def part2(problem: P): P2 =
    ???

  val parser = grid(chars('@' -> Robot, 'S' -> Shelter, '.' -> Path), ignore = "#")
    .map(m =>
      Region(
        robots = m.filter(_._2 == Robot).keySet,
        shelters = m.filter(_._2 == Shelter).keySet,
        paths = m.keySet
      )
    )
    .blocks
    .as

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
