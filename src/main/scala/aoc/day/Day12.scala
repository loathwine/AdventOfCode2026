package aoc.day

import aoc.common.{GraphUtil, Util}
import aoc.common.Input.InputString
import aoc.common.Vector
import aoc.common.Vector.{Dir, Pos}
import aoc.common.parser.Parser
import aoc.common.parser.ParserDsl.*
import aoc.day.DayCase.{Puzzle, Test}

/*
  There is something magical with the input. Only the openings in the middle of the sides are relevant.
  The others can't reach another edge. And the pattern also continues after each recursion.

  This massively simplifies the problem and we can recurse (with dynamic programming) more easily.

  Helpful concept: each "node" is a position (identifying a tile) and a side we're at.
  ##.##
  #####
  .###.
  #####
  ##.##
 */
object Day12 extends Day:
  type P1 = BigInt
  type P2 = Int
  type P  = Problem

  type RoomId = Char

  enum Side:
    case West, North, East, South
    def asDir: Dir    = this match
      case West  => Dir.West
      case North => Dir.North
      case East  => Dir.East
      case South => Dir.South
    def reverse: Side = this match
      case West  => East
      case North => South
      case East  => West
      case South => North

  case class Room(recursive: Map[Pos, RoomId], mundane: Set[Pos]):
    private lazy val sideLen         = recursive.keySet.map(_.x).size
    lazy val edgePos: Map[Side, Pos] = Map(
      Side.West  -> Pos(0, sideLen / 2),
      Side.North -> Pos(sideLen / 2, sideLen - 1),
      Side.East  -> Pos(sideLen - 1, sideLen / 2),
      Side.South -> Pos(sideLen / 2, 0),
    )
  end Room

  case class Node(p: Pos, side: Side)
  case class Edge(from: Node, to: Node, cost: BigInt)
  case class Problem(rooms: Map[RoomId, Room]):
    var memo: Map[(Int, RoomId, Side), Map[Side, BigInt]] = Map.empty

    def solve(expansions: Int, roomId: RoomId, from: Side, to: Side): Option[BigInt] =
      costsFrom(expansions, roomId, from).get(to)

    // Cost from the `from` door of a room to every other door it can reach.
    //
    // A room is a board of tiles, and we are always standing at a door (a side opening) of one tile.
    // Leftover expansions: the board is recursive grid and each tile is a room one level down.
    // No expansions: the board is the mundane grid. Crossing inside a tile costs 0 so we only pay the cost of going to another tile.
    def costsFrom(expansions: Int, roomId: RoomId, from: Side): Map[Side, BigInt] =
      val key = (expansions, roomId, from)
      if memo.contains(key) then memo(key)
      else
        val room = rooms(roomId)

        def isOnBoard(p: Pos): Boolean =
          if expansions == 0 then room.mundane.contains(p) else room.recursive.contains(p)

        // Moving inside the tile at p from one of its doors to the others.
        def crossTile(p: Pos, side: Side): Map[Side, BigInt] =
          if expansions == 0 then Side.values.filterNot(_ == side).map(_ -> BigInt(0)).toMap
          else costsFrom(expansions - 1, room.recursive(p), side)

        val start       = Node(room.edgePos(from), from)
        val (costTo, _) =
          // It is more effective with one shortestPathToAll than many shortest path searches between doors.
          GraphUtil.shortestPathToAll[Node, Edge, BigInt](
            start,
            { case node @ Node(p, side) =>
              // 1. Step through the door into the neighbouring tile (costing 1).
              val p2    = p + side.asDir
              val step  = Option.when(isOnBoard(p2))(Edge(node, Node(p2, side.reverse), 1))
              // 2. Or move inside the tile to another of its doors, e.g. from north door to east door.
              val cross = crossTile(p, side).map((dest, cost) => Edge(node, Node(p, dest), cost))
              step.toList ++ cross
            },
            _.to,
            _.cost
          )
        val res         = Side.values
          .filterNot(_ == from)
          .flatMap(to => costTo.get(Node(room.edgePos(to), to)).map(to -> _))
          .toMap

        memo = memo.updated(key, res)
        res
      end if
    end costsFrom
  end Problem

  def part1(problem: P): P1 =
    problem.solve(9, 'T', Side.West, Side.East).get

  def part2(problem: P): P2 =
    ??? // There is no part 2

  val parseRoom: Parser[(RoomId, Room)] = p"""Room "$char":
                     |
                     |${Util.grid(char)}
                     |
                     |${Util.grid(char('.'), ignore = "#")}""".map((roomId, rec, mun) =>
    roomId -> Room(rec, mun.keySet)
  )
  val parser: Parser[Problem]           = parseRoom.sepBy("\n\n\n").map(_.toMap).as

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example",
      InputString.trimmed("""Room "T":
                            |
                            |92tt9
                            |2929t
                            |TTt2T
                            |ttt29
                            |99t9t
                            |
                            |##.##
                            |##..#
                            |..#..
                            |#...#
                            |##.##
                            |
                            |
                            |Room "t":
                            |
                            |t9tt9
                            |9t2tt
                            |t9t9t
                            |tt22t
                            |9tt29
                            |
                            |##.##
                            |##..#
                            |..#..
                            |#..##
                            |##.##
                            |
                            |
                            |Room "9":
                            |
                            |92229
                            |ttt9t
                            |t2ttt
                            |t9t29
                            |9tt9t
                            |
                            |##.##
                            |###.#
                            |..#..
                            |#.###
                            |##.##
                            |
                            |
                            |Room "2":
                            |
                            |92299
                            |222t2
                            |222t2
                            |9t222
                            |29229
                            |
                            |##.##
                            |#..##
                            |..#..
                            |##..#
                            |##.##""".stripMargin),
      BigInt("19472200")
    ),
    Puzzle(puzzleInput, BigInt("992837375367356"))
  )
end Day12
