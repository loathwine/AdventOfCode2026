package aoc.day

import zio.*

import aoc.common.{GraphUtil, Util}
import aoc.common.Input.InputString
import aoc.common.Util.getFirstRepeated
import aoc.common.Vector.{Dir, Pos}
import aoc.common.parser.ImplicitParser.{*, given}
import aoc.common.parser.Parser
import aoc.day.DayCase.{Puzzle, Test}
import scala.annotation.tailrec

object Day9 extends Day:
  type P1 = Long
  type P2 = Long
  type P  = Board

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
  private val all4dirs                    = Dir.all4Dirs.toSet

  def validTraces(dirs: Set[Dir]): Set[Char] = openings.filter(x => x._2.forall(dirs.contains)).keySet

  val canConnect: Set[(Char, Char, Dir)] =
    for
      t1 <- allTraces
      t2 <- allTraces
      d  <- Dir.all4Dirs
      if openings(t1).contains(d) && openings(t2).contains(-d)
    yield (t1, t2, d)

  type RegionId = Int
  case class RegionStore private (
    private val regions: Map[Pos, RegionId],
    private val regionHierarchy: Map[RegionId, RegionId],
    private val regionOpenings: Map[RegionId, Set[Pos]] // 0, 1, or 2 openings.
  ):
    @tailrec
    private def findRoot(regionId: RegionId): RegionId =
      val parentId = regionHierarchy.getOrElse(regionId, regionId)
      if parentId == regionId then regionId
      else findRoot(parentId)

    def regionCount: Int                                         = regionHierarchy.keySet.map(findRoot).size
    def freeRegion: RegionId                                     = regionHierarchy.keys.maxOption.fold(0)(_ + 1)
    def regionOf(p: Pos): Option[RegionId]                       = regions.get(p).map(findRoot)
    def merged(r1: RegionId, r2: RegionId, at: Pos): RegionStore =
      val root1       = findRoot(r1)
      val root2       = findRoot(r2)
      val newOpenings = Set(root1, root2).flatMap(regionOpenings).filterNot(_ == at)
      RegionStore(regions, regionHierarchy.updated(root1, root2), regionOpenings.updated(root2, newOpenings))

    def extended(regionId: RegionId, newPos: Pos, newOpenPos: Set[Pos]): RegionStore =
      val rootId = findRoot(regionId)
      RegionStore(
        regions.updated(newPos, rootId),
        regionHierarchy.updated(rootId, rootId),
        regionOpenings.updatedWith(rootId)(prev => Some((prev.getOrElse(Set.empty) - newPos) ++ newOpenPos))
      )
  end RegionStore

  object RegionStore:
    def fromBoard(board: Board): RegionStore =
      @tailrec
      def findRegions(
        rem: Set[Pos],
        acc: (Map[Pos, RegionId], Set[RegionId]),
        regionId: RegionId
      ): (Map[Pos, RegionId], Set[RegionId]) =
        rem.headOption match
          case Some(head) =>
            // BFS to find region
            val region = GraphUtil
              .bfs[Pos](
                head,
                v =>
                  val trace = board.tiles(v)
                  for
                    d            <- Dir.all4Dirs
                    n             = v + d
                    neighborTile <- board.tiles.get(n)
                    if neighborTile != '.'
                    if canConnect.contains((trace, neighborTile, d))
                  yield n
              )
              .flatten
              .toSet
            findRegions(rem -- region, (acc._1 ++ region.map(_ -> regionId), acc._2 + regionId), regionId + 1)
          case None       => acc

      val (regions, regionIds)           = findRegions(board.tiles.filterNot(_._2 == '.').keySet, Map.empty -> Set.empty, 0)
      // A region's openings are the '.' cells its two loose ends point into.
      def danglingEnds(p: Pos): Set[Pos] =
        openings(board.tiles(p)).map(p + _).filter(n => board.tiles.get(n).contains('.'))

      val openingsByRegion = regions.toList.groupMapReduce(_._2)((p, _) => danglingEnds(p))(_ ++ _)

      RegionStore(
        regions,
        regionIds.map(x => x -> x).toMap,
        regionIds.map(id => id -> openingsByRegion.getOrElse(id, Set.empty)).toMap
      )
    end fromBoard
  end RegionStore

  case class Board(tiles: Map[Pos, Char]):
    def deduced: Board =
      def deduce(b: Map[Pos, Char]): Map[Pos, Char] = b.map { (p, c) =>
        if c != '.' then p -> c
        else
          val required = all4dirs.filter { d =>
            (for
              c2  <- b.get(p + d)
              set <- openings.get(c2)
            yield set.contains(-d)).getOrElse(false)
          }
          val possible = required ++ all4dirs.filter { d =>
            b.get(p + d).contains('.')
          }

          val d = Seq(required, possible).flatMap(onlyValidTrace.get).headOption.getOrElse(c)
          p -> d
      }
      Board(LazyList.iterate(tiles)(deduce).getFirstRepeated)

    def printTime: Long =
      val maxY = tiles.map(_._1.y).max
      tiles.toList.map { (p, c) =>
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

    // We have another condition. We can only form a loop, if it includes all traces.
    def megaDeduce: Board =
      def findSingleLoop(rs: RegionStore, tiles: Map[Pos, Char], remaining: List[Pos]): Option[Board] =
        remaining match
          case Nil      => Option.when(rs.regionCount == 1)(Board(tiles))
          case p :: rem =>
            // We need to find alternatives for p and try them one by one.
            val (required, free) = all4dirs
              .flatMap { d =>
                tiles.get(p + d).collect {
                  case '.'                             => Right(d) // undecided neighbour: could connect
                  case c2 if openings(c2).contains(-d) => Left(d)  // neighbour points at me: must connect
                }
              }
              .partitionMap(identity)

            (for
              (trace, open) <- openings.iterator
              if required.subsetOf(open) // If an opening is directed towards me, I meet it

              // All my openings either go to another opening, or into a free direction '.'.
              if open.subsetOf(
                required ++ free
              )

              Seq(p1, p2) = open.toSeq.map(p + _)
              maybeR1     = rs.regionOf(p1)
              maybeR2     = rs.regionOf(p2)

              // invariant: having a region also means that there is a trace there.
              newRs <- (maybeR1, maybeR2) match
                         case (Some(r1), Some(r2)) =>
                           val res = rs.merged(r1, r2, p).extended(r1, p, Set.empty)
                           // Don't create a loop if there are more regions left.
                           if r1 != r2 then Some(res) // Just joining two different chains, this is always ok
                           else Option.when(rem.isEmpty && res.regionCount == 1)(res) // Last move, closing the loop.
                         case (Some(r1), None)     => Some(rs.extended(r1, p, Set(p2)))
                         case (None, Some(r2))     => Some(rs.extended(r2, p, Set(p1)))
                         case (None, None)         => Some(rs.extended(rs.freeRegion, p, Set(p1, p2)))

              newTiles   = tiles.updated(p, trace)
              fineBoard <- findSingleLoop(newRs, newTiles, rem)
            yield fineBoard).nextOption()
      findSingleLoop(RegionStore.fromBoard(this), tiles, tiles.filter(_._2 == '.').keys.toList.sortBy(p => (-p.y, p.x)))
        .getOrElse(throw new IllegalArgumentException("Unexpected board has no solution!"))
    end megaDeduce

  end Board

  def part1(board: P): P1 =
    board.deduced.printTime

  def part2(board: P): P2 =
    board.deduced.megaDeduce.printTime

  val parser = Util.grid("|-F7JL.".map(Parser.parseChar).reduce(_ orElse _), ignore = "#").map(Board.apply)

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example",
      InputString.trimmed("""...#..
                            |......
                            |F...F.
                            |L..7..
                            |......
                            |...#..""".stripMargin),
      290521,
      662985
    ),
    Test(
      "tiny",
      InputString.trimmed("""F-7
                          ||#|
                          |L-J""".stripMargin),
      50104,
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
      1853455,
      2663193
    ),
    Puzzle(puzzleInput, 8055099007L, 8729634752L)
  )
end Day9
