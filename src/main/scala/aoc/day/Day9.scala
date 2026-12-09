package aoc.day

import zio.*

import aoc.common.{Parser, Util}
import aoc.common.ImplicitParser.{*, given}
import aoc.common.Input.InputString
import aoc.common.Util.getFirstRepeated
import aoc.common.Vector.{Dir, Pos}
import aoc.day.DayCase.{Puzzle, Test}

object Day9 extends Day:
  type P1 = Long
  type P2 = Int

  type Trace = '|' | '-' | 'F' | '7' | 'L' | 'J'
  val allTraces = Set[Trace]('|', '-', 'F', '7', 'L', 'J')

  /*
  | takes 2 microseconds to print.
  - takes 3 microseconds to print.
  F takes 5 microseconds to print.
  7 takes 7 microseconds to print.
  L takes 11 microseconds to print.
  J takes 13 microseconds to print.
   */

  val openings: Map[Char, Set[Dir]]       =
    Map(
      '|' -> Set(Dir.North, Dir.South),
      '-' -> Set(Dir.West, Dir.East),
      'F' -> Set(Dir.East, Dir.South),
      '7' -> Set(Dir.West, Dir.South),
      'J' -> Set(Dir.North, Dir.West),
      'L' -> Set(Dir.North, Dir.East)
    )
  val onlyValidTrace: Map[Set[Dir], Char] = openings.map(_.swap)

  val canConnect: Set[(Char, Char, Dir)] =
    for
      t1 <- allTraces
      t2 <- allTraces
      d  <- Dir.all4Dirs
      if openings(t1).contains(d) && openings(t2).contains(-d)
    yield (t1, t2, d)

  def deduce(board: Map[Pos, Char]): Map[Pos, Char] =
//    println(Util.visualizeMap(board, _.toString) + "\n\n")
    board.map { (p, c) =>
      if c != '.' then p -> c
      else
        val required = Dir.all4Dirs.toSet.filter { d =>
          (for
            c2  <- board.get(p + d)
            set <- openings.get(c2)
          yield set.contains(-d)).getOrElse(false)
        }
        val possible = required ++ Dir.all4Dirs.toSet.filter { d =>
          board.get(p + d).contains('.')
        }

        val d = Seq(required, possible).flatMap(onlyValidTrace.get).headOption.getOrElse(c)
        p -> d
    }
  end deduce

  def printTime(board: Map[Pos, Char]): Long =
    val maxY = board.map(_._1.y).max
    board.toList.map { (p, c) =>
      val base = c match
        case '|' => 2
        case '-' => 3
        case 'F' => 5
        case '7' => 7
        case 'L' => 11
        case 'J' => 13
        case _   => 0

      val posFactorY = 1 + maxY - p.y
      val posFactorX = p.x * 1000
      val posFactor  = posFactorY + posFactorX

      base.toLong * posFactor
    }.sum

  def part1(in: String): Task[P1] = ZIO.attempt {
    val board   = Util.mapParser(Parser.parseAnyChar, ignore = Some(Parser.parseChar('#'))).unsafeParse(in)
    val deduced = LazyList.iterate(board)(deduce).getFirstRepeated
    printTime(deduced)
  }

  def part2(in: String): Task[P2] = ZIO.attempt {
    val board   = Util.mapParser(Parser.parseAnyChar, ignore = Some(Parser.parseChar('#'))).unsafeParse(in)
    val deduced = LazyList.iterate(board)(deduce).getFirstRepeated
    println(deduced.count(_._2 == '.'))
    ???
  }

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example",
      InputString.trimmed("""...#..
                            |......
                            |F...F.
                            |L..7..
                            |......
                            |...#..""".stripMargin),
      290521
    ),
    Test(
      "tiny",
      InputString.trimmed("""F-7
                          ||#|
                          |L-J""".stripMargin),
      50104
    ),
    Test(
      "large",
      InputString.trimmed("""..........
                            |.|.F..|...
                            |..|....-..
                            |...L.F-..J
                            |L...#...-.
                            |.....-...|
                            |..7#L..|..
                            ||.........
                            |..||..-.-.
                            |..........""".stripMargin),
      1853455
    ),
    Puzzle(puzzleInput)
  )
end Day9
