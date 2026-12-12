package aoc.day

import aoc.common.{GraphUtil, Util}
import aoc.common.Input.InputString
import aoc.common.Vector
import aoc.common.Vector.{Dir, Pos}
import aoc.common.parser.Parser
import aoc.common.parser.ParserDsl.*
import aoc.day.Day12.Connection
import aoc.day.Day12.Connection.WestEast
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
    def asDir: Dir = this match
      case West  => Dir.West
      case North => Dir.North
      case East  => Dir.East
      case South => Dir.South
    def reverse    = this match
      case West  => East
      case North => South
      case East  => West
      case South => North
  enum Connection:
    case WestNorth, WestEast, WestSouth, NorthSouth, EastNorth, EastSouth
    def sides: (Side, Side) = this match
      case WestNorth  => (Side.West, Side.North)
      case WestEast   => (Side.West, Side.East)
      case WestSouth  => (Side.West, Side.South)
      case NorthSouth => (Side.North, Side.South)
      case EastNorth  => (Side.East, Side.North)
      case EastSouth  => (Side.East, Side.South)
    def sidesSet: Set[Side] = Set(sides._1, sides._2)

    override def toString: String = this match
      case WestNorth  => "W/N"
      case WestEast   => "-"
      case WestSouth  => "W\\S"
      case NorthSouth => "|"
      case EastNorth  => "N\\E"
      case EastSouth  => "S/E"

  object Connection:
    def of(a: Side, b: Side): Option[Connection] = values.find(_.sidesSet == Set(a, b))

  case class Room(recursive: Map[Pos, RoomId], mundane: Set[Pos]):
    private lazy val recSideLen             = recursive.keySet.map(_.x).size
    lazy val recEdgePos                     = Map(
      Side.West  -> Pos(0, recSideLen / 2),
      Side.North -> Pos(recSideLen / 2, recSideLen - 1),
      Side.East  -> Pos(recSideLen - 1, recSideLen / 2),
      Side.South -> Pos(recSideLen / 2, 0),
    )
    // The door in the middle of each side. North is up, which is max y.
    lazy val mundaneEdgePos: Map[Side, Pos] =
      val box  = Vector.findBoundingBoxIncl(mundane)
      val mid  = Pos((box.min.x + box.max.x) / 2, (box.min.y + box.max.y) / 2)
      Map(
        Side.West  -> Pos(box.min.x, mid.y),
        Side.North -> Pos(mid.x, box.max.y),
        Side.East  -> Pos(box.max.x, mid.y),
        Side.South -> Pos(mid.x, box.min.y)
      )

    lazy val shortestMundanePaths: Map[Connection, Int] =
      for
        (from, start) <- mundaneEdgePos
        (costTo, _)    = GraphUtil.shortestPathToAll[Pos, Pos, Int](
                           start,
                           p => Dir.all4Dirs.map(p + _).filter(mundane.contains),
                           identity,
                           _ => 1
                         )
        (to, end)     <- mundaneEdgePos
        if from.ordinal < to.ordinal // distances are symmetric, so each pair once
        cost <- costTo.get(end)
        conn  = Connection.of(from, to).getOrElse(throw new IllegalStateException("Unexpected connection"))
      yield conn -> cost

    def show: String = Util.visualizeMap(mundane.map(_ -> ".").toMap, emptySpace = "#")
  end Room

  case class Node(p: Pos, side: Side)
  case class Edge(from: Node, to: Node, cost: BigInt)
  case class Problem(rooms: Map[RoomId, Room]):
    var memo: Map[(Int, RoomId, Connection), Option[BigInt]] = Map.empty

    def solve(expansions: Int, roomId: RoomId, connection: Connection): Option[BigInt] =
      val key = (expansions, roomId, connection)
      if memo.contains(key) then memo(key)
      else
        val room = rooms(roomId)
        val res  =
          if expansions == 0 then room.shortestMundanePaths.get(connection).map(BigInt(_))
          else
            // Need to expand each room, but I should still enter and exit in same places
            val List(sideA, sideB) = connection.sides.toList.sortBy(_.ordinal)
            val start              = Node(room.recEdgePos(sideA), sideA)
            val end                = Node(room.recEdgePos(sideB), sideB)
            GraphUtil
              .shortestPath[Node, Edge, BigInt](
                start,
                _ == end,
                { case node @ Node(p, sideOrigin) =>
                  val tile = room.recursive(p) // The tile we are on, e.g t
                  // We're always standing near a door (a side opening)
                  // We either 1. step through the door into another tile on the recursive board (costing 1).
                  // Or we 2. move inside the tile only, e.g. from north door to east door.

                  Side.values.flatMap { sideDest =>
                    if sideDest == sideOrigin then
                      val p2 = p + sideDest.asDir // Neighbor
                      Option.when(room.recursive.contains(p2))(Edge(node, Node(p2, sideOrigin.reverse), 1))
                    else
                      val costToReachSideDest = solve(expansions - 1, tile, Connection.of(sideOrigin, sideDest).get)
                      costToReachSideDest.map(cost => Edge(node, Node(p, sideDest), cost))
                  }
                },
                _.to,
                _.cost
              )
              .map(_._2)

        memo = memo.updated(key, res)
        res
      end if
    end solve

    // For visualization and investigating input data.
    def expanded1: Problem =
      // Side length of the rooms being placed. All rooms are the same size and have a door on every side.
      val size = Vector.findBoundingBoxIncl(rooms.head._2.mundane).max.x + 1
      Problem(rooms.map { (id, room) =>
        val mundane = for
          (cell, subId) <- room.recursive.toSet
          p             <- rooms(subId).mundane
        yield Pos(cell.x * size + p.x, cell.y * size + p.y)
        id -> Room(room.recursive, mundane)
      })
  end Problem

  def part1(problem: P): P1 =
    problem.solve(9, 'T', WestEast).get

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
