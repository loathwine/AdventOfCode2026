package aoc.day

import zio.*

import aoc.common.GraphUtil
import aoc.common.Input.InputString
import aoc.common.Util.grid
import aoc.common.Vector.{isClockwise, Dir, Pos}
import aoc.common.parser.Parser
import aoc.common.parser.ParserDsl.*
import aoc.day.DayCase.{Puzzle, Test}

object Day10 extends Day:
  type P1 = Long
  type P2 = Long
  type P  = Problem

  enum Tile:
    case Robot
    case Shelter
    case Path
  import Tile.*

  case class Region(robots: Set[Pos], shelters: Set[Pos], paths: Set[Pos]):
    // We're assuming two robots can never be in the same place. They are walled off from each other.
    // This is true for input data. There is only one robot and shelter per subdivided region.
    private def neighbors(p: Pos): Seq[Pos]                      = Dir.all4Dirs.map(p + _).filter(paths.contains)
    private lazy val shortestPathToNearestShelter: Map[Pos, Int] =
      shelters
        .flatMap(shelter => GraphUtil.shortestPathToAll[Pos, Pos, Int](shelter, neighbors, identity, _ => 1)._1)
        .toMap

    def fewestInstrOneByOne: Int =
      robots.iterator
        .map(shortestPathToNearestShelter.apply)
        .sum

    def fewestInstrAllAtOnce: Int =
      GraphUtil
        .aStar[Set[Pos], Set[Pos], Int](
          robots,
          _ == shelters,
          curr =>
            Dir.all4Dirs.map(d =>
              curr.map { p =>
                val n = p + d
                if paths.contains(n) then n else p
              }
            ),
          identity,
          _ => 1,
          _.map(shortestPathToNearestShelter).max
        )
        .map(_._2)
        .get
  end Region

  case class Problem(regions: List[Region])

  def part1(problem: P): P1 =
    problem.regions.map(_.fewestInstrOneByOne).map(_.toLong).product

  def part2(problem: P): P2 =
    problem.regions.map(_.fewestInstrAllAtOnce).map(_.toLong).product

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
      48384,
      11424
    ),
    Puzzle(puzzleInput, 27845836800L, 684968400L)
  )
end Day10
