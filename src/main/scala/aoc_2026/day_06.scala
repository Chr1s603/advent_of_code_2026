package aoc_2026

import collection.mutable

def day_06(): (Int, Int) =
  val connection_strings = io.Source.fromResource("day_06.txt").getLines().toList

  val connections = mutable.Map[Int, mutable.Set[Int]]()
  for c <- connection_strings do
    val split = c.split("-")
    val id = split(0).toInt
    val connected_ids = split(1).split(',').map(_.toInt)

    for conn <- connected_ids do
      connections.getOrElseUpdate(id, mutable.Set.empty) += conn
      connections.getOrElseUpdate(conn, mutable.Set.empty) += id

  // We are moving from an edge towards the middle:
  // A - B - C
  // |   |   |
  // D - E - F
  // |   |   |
  // G - H - I
  // Get two neighbors not already visited from last innermost and found shared node: That's the new innermost.
  // 4x BFS from all edges would also work but is way slower!
  val width: Int = math.sqrt(connections.size).toInt // Grid is a square!
  val edge = connections.find((_, connected) => connected.size == 2).get

  val visited = mutable.Set[Int](edge._1)
  var last_innermost = edge
  for _ <- 1 to (width - 1) / 2 do
    val candidates = last_innermost._2.toList
      .flatMap(connections.apply)
      .filterNot(visited.contains)
      .groupMapReduce(identity)(_ => 1)(_ + _) // Occurrences Map

    val subs = candidates.maxBy(_._2)._1

    visited ++= candidates.keySet
    last_innermost = (subs, connections(subs))

  val solution_1 = last_innermost._1
  val solution_2 = 0

  (solution_1, solution_2)
