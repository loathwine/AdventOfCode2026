package aoc.common

import scala.collection.View
import scala.collection.mutable

object GraphUtil:

  def bfs[Vertex](
    start: Vertex,
    neighborFn: Vertex => IterableOnce[Vertex]
  ): View[Set[Vertex]] =
    type State = (frontier: Set[Vertex], visited: Set[Vertex])
    def advance(frontier: Set[Vertex], visited: Set[Vertex]): State =
      val nextFrontier = frontier.flatMap(neighborFn).filterNot(visited)
      (frontier = nextFrontier, visited = visited ++ nextFrontier)
    LazyList
      .iterate((frontier = Set(start), visited = Set(start)))(s => advance(s.frontier, s.visited))
      .map(_.frontier)
      .takeWhile(_.nonEmpty)
      .view

  def shortestPath[Vertex, Edge, Cost: Numeric](
    from: Vertex,
    reachedTo: Vertex => Boolean,
    neighborFn: Vertex => Seq[Edge],
    edgeDestinationFn: Edge => Vertex,
    costFn: Edge => Cost
  )(implicit
    N: Numeric[Cost]
  ): Option[(List[Vertex], Cost)] =
    if reachedTo(from) then return Some(Nil, N.zero)
    var previousVertex: Map[Vertex, Vertex]      = Map()
    case class PathEnding(prev: Vertex, end: Vertex, pathCost: Cost)
    implicit val ord: Ordering[PathEnding]       = (x: PathEnding, y: PathEnding) => N.compare(y.pathCost, x.pathCost)
    val queue: mutable.PriorityQueue[PathEnding] =
      scala.collection.mutable.PriorityQueue[PathEnding](
        neighborFn(from)
          .map(e => PathEnding(from, edgeDestinationFn(e), costFn(e)))*
      )

    var foundTo  = Option.empty[Vertex]
    var distance = N.zero
    while queue.nonEmpty && foundTo.isEmpty do
      val pathEnd = queue.dequeue()
      if !previousVertex.contains(pathEnd.end) then
        // Found shortest path to this vertex
        previousVertex = previousVertex + (pathEnd.end -> pathEnd.prev)
        if reachedTo(pathEnd.end) then
          foundTo = Some(pathEnd.end)
          distance = pathEnd.pathCost
        else
          queue.addAll(
            neighborFn(pathEnd.end).map(e =>
              PathEnding(pathEnd.end, edgeDestinationFn(e), N.plus(costFn(e), pathEnd.pathCost))
            )
          )

    foundTo.map(to =>
      // Extract path
      (LazyList.iterate(to)(previousVertex).takeWhile(_ != from).reverse.prepended(from).toList, distance)
    )
  end shortestPath

  /** A* search. Returns the path (including `from`) and its cost.
    *
    * `estimatedRemainingCost` estimates the remaining cost from a vertex. It must never overestimate,
    * constant zero is fine but is plain Dijkstra.
    */
  def aStar[Vertex, Edge, Cost](
    from: Vertex,
    reachedTo: Vertex => Boolean,
    neighborFn: Vertex => IterableOnce[Edge],
    edgeDestinationFn: Edge => Vertex,
    costFn: Edge => Cost,
    estimatedRemainingCost: Vertex => Cost
  )(using N: Numeric[Cost]): Option[(List[Vertex], Cost)] =
    case class PathEnding(prev: Option[Vertex], end: Vertex, pathCost: Cost, estimate: Cost)
    // PriorityQueue is a max-heap: lowest estimate (g + h) first, ties broken by highest g (deepest first).
    given Ordering[PathEnding] = (x: PathEnding, y: PathEnding) =>
      N.compare(y.estimate, x.estimate) match
        case 0 => N.compare(x.pathCost, y.pathCost)
        case c => c

    val previousVertex = mutable.HashMap.empty[Vertex, Option[Vertex]] // Doubles as the closed set.
    val queue          = mutable.PriorityQueue(PathEnding(None, from, N.zero, estimatedRemainingCost(from)))

    var found = Option.empty[PathEnding]
    while queue.nonEmpty && found.isEmpty do
      val pathEnd = queue.dequeue()
      if !previousVertex.contains(pathEnd.end) then
        previousVertex(pathEnd.end) = pathEnd.prev
        if reachedTo(pathEnd.end) then found = Some(pathEnd)
        else
          neighborFn(pathEnd.end).iterator.foreach { e =>
            val to = edgeDestinationFn(e)
            if !previousVertex.contains(to) then
              val cost = N.plus(pathEnd.pathCost, costFn(e))
              queue.enqueue(PathEnding(Some(pathEnd.end), to, cost, N.plus(cost, estimatedRemainingCost(to))))
          }

    found.map { pathEnd =>
      val path = List.unfold(Option(pathEnd.end))(_.map(v => v -> previousVertex(v))).reverse
      path -> pathEnd.pathCost
    }
  end aStar

  def shortestPathToAll[Vertex, Edge, Cost: Numeric](
    from: Vertex,
    neighborFn: Vertex => Seq[Edge],
    edgeDestinationFn: Edge => Vertex,
    costFn: Edge => Cost
  )(implicit
    N: Numeric[Cost]
  ): (Map[Vertex, Cost], Map[Vertex, Vertex]) =
    var previousVertex: Map[Vertex, Vertex]      = Map()
    var shortestCostTo: Map[Vertex, Cost]        = Map(from -> N.zero)
    case class PathEnding(prev: Vertex, end: Vertex, pathCost: Cost)
    implicit val ord: Ordering[PathEnding]       = (x: PathEnding, y: PathEnding) => N.compare(y.pathCost, x.pathCost)
    val queue: mutable.PriorityQueue[PathEnding] =
      scala.collection.mutable.PriorityQueue[PathEnding](
        neighborFn(from)
          .map(e => PathEnding(from, edgeDestinationFn(e), costFn(e)))*
      )

    while queue.nonEmpty do
      val pathEnd = queue.dequeue()
      if !previousVertex.contains(pathEnd.end) then
        // Found shortest path to this vertex
        shortestCostTo = shortestCostTo + (pathEnd.end -> pathEnd.pathCost)
        previousVertex = previousVertex + (pathEnd.end -> pathEnd.prev)
        queue.addAll(
          neighborFn(pathEnd.end).map(e =>
            PathEnding(pathEnd.end, edgeDestinationFn(e), N.plus(costFn(e), pathEnd.pathCost))
          )
        )

    (shortestCostTo, previousVertex)
  end shortestPathToAll

  // This finds all shortest paths as there could be many with same cost.
  // Returns map with previous vertices for each vertex in a shortest path.
  def allShortestPaths[Vertex, Edge, Cost: Numeric](
    from: Vertex,
    reachedTo: Vertex => Boolean,
    neighborFn: Vertex => Seq[Edge],
    edgeDestinationFn: Edge => Vertex,
    costFn: Edge => Cost
  )(using
    N: Numeric[Cost],
    O: Ordering[Cost]
  ): Option[(Map[Vertex, List[Vertex]], Cost)] =
    if reachedTo(from) then return Some(Map.empty, N.zero)
    var previousVertices: Map[Vertex, List[Vertex]] = Map.empty
    var shortestCostTo: Map[Vertex, Cost]           = Map(from -> N.zero)
    case class PathEnding(prev: Vertex, end: Vertex, pathCost: Cost)
    implicit val ord: Ordering[PathEnding]          = (x: PathEnding, y: PathEnding) => N.compare(y.pathCost, x.pathCost)
    val queue: mutable.PriorityQueue[PathEnding]    =
      scala.collection.mutable.PriorityQueue[PathEnding](
        neighborFn(from)
          .map(e => PathEnding(from, edgeDestinationFn(e), costFn(e)))*
      )

    var foundTo  = Option.empty[PathEnding]
    var done     = false
    var distance = N.zero
    while queue.nonEmpty && !done do
      val pathEnd = queue.dequeue()
      if foundTo.exists(f => O.lt(f.pathCost, pathEnd.pathCost))
      then done = true
      else if pathEnd.end != from then
        previousVertices.get(pathEnd.end) match
          case None                                                          =>
            // Found first shortest path to this vertex
            previousVertices = previousVertices + (pathEnd.end -> (pathEnd.prev :: Nil))
            if reachedTo(pathEnd.end) then
              foundTo = Some(pathEnd)
              distance = pathEnd.pathCost

            shortestCostTo = shortestCostTo + (pathEnd.end -> pathEnd.pathCost)
            queue.addAll(
              neighborFn(pathEnd.end).map(e =>
                PathEnding(pathEnd.end, edgeDestinationFn(e), N.plus(costFn(e), pathEnd.pathCost))
              )
            )
          case Some(prev) if shortestCostTo(pathEnd.end) == pathEnd.pathCost =>
            // Found another shortest path to this vertex
            previousVertices = previousVertices.updatedWith(pathEnd.end)(_ => Some(pathEnd.prev :: prev))
          case _                                                             =>
            // Not shortest path.
            ()
      end if
    end while

    foundTo.map(_ => previousVertices -> distance)
  end allShortestPaths

end GraphUtil
