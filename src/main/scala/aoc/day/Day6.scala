package aoc.day

import zio.*

import aoc.common.{GraphUtil, ImplicitParser, Parser, Util}
import aoc.common.ImplicitParser.{*, given}
import aoc.common.Input.InputString
import aoc.common.Vector.Pos
import aoc.day.DayCase.{Puzzle, Test}

/*
  4--9--2
  |  |  |
  1--6--5
  |  |  |
  3--8--7

  Part 1.
  Corners are easy to find. Idea is to do BFS from any corner until finding the orthogonal corners, then
  BFS from one of those corners, then take the intersection of their frontiers to get the middle.

  Part 2.
  I think we can create an arbitrary coordinate system using three corners.
  We just assign one corner to be origo, another to be X axis and third to by Y axis.
  Then we walk along edges (with adj 3) from origo to X corner, and assign coordinates, same with Y.

  Actually we can just start in one corner and its immediate neighbors and do a BFS.
      4--9--2
      |  |  |
      Y--6--5
      |  |  |
  --> O--X--7

  At any point in the BFS we know the frontier, and we have assigned coordinates to previous frontier.
  Growing:            Shrinking:
  ?                   K--?
  |                      |
  K--?                   K
     |
     K--?
        |
        K--?
  For ?, we look at its neighbors. We should find 1 (we're expanding and on the edge) or
  2 (we're in the middle or shrinking and on the edge) that has coordinates.

  2 known neighbors:
  (x-1, y+1)  --   ?
                   |
                 (x, y)

  1 known neighbor, two cases:
                   ?  // ? = (0, y + 1)
                   |
                 (0, y)         OR      (x, 0) -- ?   // ? = (x+1, 0)

  Finally, we have a coordinate for every number.
  Then we need to find the flipping/rotatation of the coordinate system so the three lights end up in the correct coordinates.
  Then we can correctly name the coordinate of light ID 2026.

  Ah, actually we're assuming that the lights have distance 1 to each other, which doesn't seem to be the case.
  We're missing a scaling factor.

  Update: We were not missing a scaling factor. We were missing an offset.
 */
object Day6 extends Day:
  type P1 = Int
  type P2 = Pos

  type Vertex = Int

  case class Graph(adj: Map[Vertex, List[Vertex]])
  case class Problem(target: Vertex, fixed: Map[Vertex, Pos], graph: Graph)

  object Problem:
    private case class Edge(from: Vertex, to: Vertex)
    private val parseGraph: Parser[Graph] = Parser
      .separatedBy("\n")(
        for
          from <- Parser.parseInt(10)
          _    <- Parser.eatString("-")
          tos  <- Parser.separatedBy(",")(Parser.parseInt(10))
        yield tos.map(Edge(from, _))
      )
      .map { edgeLists =>
        val edges         = edgeLists.flatten.toSet
        val edgesBothDirs = edges ++ edges.map(edge => Edge(edge.to, edge.from))
        Graph(edgesBothDirs.toList.groupMap(_.from)(_.to))
      }

    given Parser[Problem] = for
      target <- Parser.parseInt(10) <* "\n"
      fixed  <- Parser
                  .separatedBy("\n")(
                    for // 1:x,y
                      id <- Parser.parseInt(10) <* ":"
                      x  <- Parser.parseInt(10) <* ","
                      y  <- Parser.parseInt(10)
                    yield id -> Pos(x, y)
                  )
                  .map(_.toMap)
      _      <- Parser.eatString("\n")
      graph  <- parseGraph
    yield Problem(target, fixed, graph)
  end Problem

  def part1(in: String): Task[P1] = ZIO.attempt {
    val graph              = ImplicitParser.unsafeParse[Problem](in).graph
    val numVertices        = graph.adj.size
    val diagWidth          = math.sqrt(numVertices).round.toInt
    val corners            = graph.adj.filter(_._2.size == 2).keySet
    val aCorner            = corners.head
    val midDiag            = GraphUtil.bfs(aCorner, graph.adj).drop(diagWidth - 1).head
    val orthogonalCorners  = midDiag.intersect(corners)
    val anOrthogonalCorner = orthogonalCorners.head
    val midDiagOrthogonal  = GraphUtil.bfs(anOrthogonalCorner, graph.adj).drop(diagWidth - 1).head
    val mid                = midDiag.intersect(midDiagOrthogonal)
    mid.head
  }

  enum CoordSysTransformation:
    case Flipped(xAxis: Boolean)
    case Rotated(clockwise90s: 1 | 2 | 3)
    def asFunction: Pos => Pos = this match
      case CoordSysTransformation.Flipped(xAxis)        =>
        if xAxis then p => Pos(-p.x, p.y) else p => Pos(p.x, -p.y)
      case CoordSysTransformation.Rotated(clockwise90s) =>
        clockwise90s match
          case 1 => _.toDir.rotated90CW.asPos
          case 2 => _.toDir.rotated90CW.rotated90CW.asPos
          case 3 => _.toDir.rotated90CCW.asPos

  case class CoordinateSystem(base: Map[Vertex, Pos], corners: Set[Vertex]):
    def viewedFrom(transformations: List[CoordSysTransformation]): Vertex => Pos =
      val transform: Pos => Pos = transformations.map(_.asFunction).fold[Pos => Pos](identity)(_ andThen _)
      // origo is still Pos(0, 0).
      // ... not beautiful but I'll just shift everything based on what is the bottom left
      val bottomLeft            = corners.map(transform compose base).minBy(p => (p.x, p.y))
      val shifted: Pos => Pos   = _ - bottomLeft
      base.apply andThen transform andThen shifted

  def part2(in: String): Task[P2] = ZIO.attempt {
    val problem = ImplicitParser.unsafeParse[Problem](in)
    val graph   = problem.graph

    val numVertices = graph.adj.size
    val diagWidth   = math.sqrt(numVertices).round.toInt

    val corners      = graph.adj.filter(_._2.size == 2).keySet
    val origo        = corners.head
    val List(x1, y1) = graph.adj(origo)

    val baseCoords =
      GraphUtil
        .bfs(origo, graph.adj)
        .drop(2)
        .foldLeft(
          Map(
            origo -> Pos(0, 0),
            x1    -> Pos(1, 0),
            y1    -> Pos(0, 1)
          )
        ) { (known, frontier) =>
          frontier.map { p =>
            val knownNeighbors = graph.adj(p).filter(known.contains)
            val pos            = knownNeighbors.map(known) match
              case List(v)      =>
                //   ?  // ? = (0, y + 1)
                //   |
                // (0, y)         OR      (x, 0) -- ?   // ? = (x+1, 0)
                if v.x == 0 then Pos(0, v.y + 1) else Pos(v.x + 1, 0)
              case List(v1, v2) =>
                //   (x-1, y+1)  --  ?
                //                   |
                //                 (x, y)
                val (south, west) = if v2.y == v1.y + 1 then (v1, v2) else (v2, v1)
                Pos(south.x, west.y)
              case other        => throw IllegalArgumentException(s"Unexpected state: $other")

            p -> pos
          }.toMap ++ known
        }

    val baseCoordSystem = CoordinateSystem(baseCoords, corners)
    // Try all permutations until we find one where all fixed coordinates make sense (with an offset factor)
    import CoordSysTransformation.*
    val combinations    = for
      flipX  <- Seq(None, Some(Flipped(true)))
      flipY  <- Seq(None, Some(Flipped(false)))
      rotate <- Seq(None, Some(Rotated(1)), Some(Rotated(2)), Some(Rotated(3)))
    yield List(flipX, flipY, rotate).flatten

    def validCoordinateSystem(transformations: List[CoordSysTransformation]): Option[(foundTarget: Pos)] =
      val f           = baseCoordSystem.viewedFrom(transformations)
      val expected    = problem.fixed.toList
      val arb         = expected.head
      val expectedPos = arb._2
      val actualPos   = f(arb._1)

      val offset                      = expectedPos - actualPos
      val offsetTransform: Pos => Pos = _ + offset.toDir
      val finalTransform              = f andThen offsetTransform

      Option.when(expected.forall((v, p) => finalTransform(v) == p))((foundTarget = finalTransform(problem.target)))

    combinations.view.flatMap(validCoordinateSystem).head.foundTarget
  }

  val cases: List[DayCase[P1, P2]] = List(
    Test(
      "example",
      InputString("""7
                    |1:11,20
                    |2:10,22
                    |3:12,20
                    |7-8
                    |6-9,8
                    |1-4,6
                    |5-7,6,2
                    |9-2,4
                    |3-1
                    |8-3""".stripMargin),
      6,
      Pos(12, 22)
    ),
    Puzzle(puzzleInput, 849, Pos(35, 39))
  )
end Day6
