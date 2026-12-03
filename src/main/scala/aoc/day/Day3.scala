package aoc.day

import zio.*

import aoc.common.{Parser, Util}
import aoc.common.ImplicitParser.{*, given}
import aoc.common.Input.InputString
import aoc.common.Vector.Pos
import aoc.day.DayCase.{Puzzle, Test}

object Day3 extends Day:
  type P1 = Int
  type P2 = Int

  val parseForrest = Util.mapParser(Parser.parseChar('#'), Some(Parser.parseChar('.'))).map(_.keySet)
  case class Square(topLeft: Pos, bottomRight: Pos):
    lazy val topRight          = Pos(bottomRight.x, topLeft.y)
    lazy val bottomLeft        = Pos(topLeft.x, bottomRight.y)
    lazy val corners: Set[Pos] = Set(topLeft, bottomRight, topRight, bottomLeft)
    def topSide: Int           = (topRight - topLeft).length.toInt

    def leftSide: Int = (bottomLeft - topLeft).length.toInt

  /*
  topLeft v
  (x1, y1)    (x2, y1)

  (x1, y2)    (x2, y2) <- BottomRight
   */

  def part1(in: String): Task[P1] = ZIO.attempt {
    val trees: Set[Pos] = parseForrest.unsafeParse(in)
    val squares         = for
      topLeft     <- trees
      bottomRight <- trees.filter(t => t.x > topLeft.x && t.y < topLeft.y)
      square       = Square(topLeft, bottomRight)
      if trees(square.topRight) && trees(square.bottomLeft)
      if square.topSide == square.leftSide
    yield Square(topLeft, bottomRight)

    squares.size
  }

  /*
  View it more like spanning a plane.
  1. p1 -> p2
  2. you can derive p3 by rotating p2
      p1 - p2
      |
      p3
  3. then derive p4 by adding p3 to p2
      p1 - p2
      |    |
      p3   p4
   */
  def part2(in: String): Task[P2] = ZIO.attempt {
    val trees: Set[Pos] = parseForrest.unsafeParse(in)
    val squares         = for
      topLeft    <- trees
      topRight   <- trees.filter(t => t.x > topLeft.x)
      topRightDir = (topRight - topLeft).toDir
      bottomLeft  = topLeft + topRightDir.rotated90CW
      if trees.contains(bottomLeft)
      bottomRight = topRight + (bottomLeft - topLeft).toDir
      if trees.contains(bottomRight)
    yield Set(topLeft, topRight, bottomLeft, bottomRight)

    squares.size
  }

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example1",
      InputString.trimmed("""#...#
                            |.....
                            |.....
                            |.....
                            |#...#""".stripMargin),
      1
    ),
    Test(
      "example2",
      InputString.trimmed(""".#..#
                            |.....
                            |.....
                            |.#..#
                            |.....""".stripMargin),
      1
    ),
    Test(
      "example3",
      InputString.trimmed(""".....
                            |.....
                            |.##..
                            |.##..
                            |.....""".stripMargin),
      1
    ),
    Test(
      "example4",
      InputString.trimmed("""#.###
                            |.##.#
                            |##.##
                            |.#.#.
                            |.##.#""".stripMargin),
      1
    ),
    Test(
      "example5",
      InputString.trimmed("""#..#
                            |.##.
                            |.##.
                            |#..#""".stripMargin),
      2
    ),
    Test(
      "example6",
      InputString.trimmed("""#...#
                            |.....
                            |..#.#
                            |.....
                            |#.#.#""".stripMargin),
      2
    ),
    Test(
      "example7",
      InputString.trimmed("""#...#..
                            |.......
                            |..#...#
                            |.......
                            |#...#..
                            |.......
                            |..#...#""".stripMargin),
      2
    ),
    Test(
      "example8",
      InputString.trimmed(""".##..
                            |.##.#
                            |.....
                            |#.##.
                            |..##.""".stripMargin),
      2
    ),
    Test(
      "example9",
      InputString.trimmed("""#.#.#
                            |.....
                            |#.#.#
                            |.....
                            |#.#.#""".stripMargin),
      5,
      6
    ),
    Test(
      "example10",
      InputString.trimmed("""#.###
                            |.##.#
                            |##.##
                            |.#.#.
                            |.##.#""".stripMargin),
      1,
      5
    ),
    Test(
      "example11_easy",
      InputString.trimmed("""###
                            |###
                            |###""".stripMargin),
      5,
      6
    ),
    Test(
      "example11",
      InputString.trimmed("""#####
                            |#####
                            |#####
                            |#####
                            |#####""".stripMargin),
      30,
      50
    ),
    Test(
      "example12",
      InputString.trimmed("""#######
                            |#######
                            |#######
                            |#######
                            |#######
                            |#######
                            |#######""".stripMargin),
      91,
      196
    ),
    Puzzle(puzzleInput, 273, 972)
  )
end Day3
