package aoc_2026

def day_06(): (Int, Int) =
  val connection_strings = io.Source.fromResource("day_06.txt").getLines().toList

  val connections = collection.mutable.Map[Int, Array[Int]]()
  for (c <- connection_strings) {
    val split = c.split("-")
    val id = split(0).toInt
    val connected_ids = split(1).split(',').map(_.toInt)
    connections.addOne((id, connected_ids))
  }
  val width: Int = math.sqrt(connections.size).toInt // Grid is a square!

  val edges = connections.find((_, connected) => connected.length == 2)
  var stack = collection.mutable.ArrayBuffer[Int](edges.get._1)
  while (stack.nonEmpty) {
    val next = stack.toVector
    stack.clear()
    for (elem <- next) {
      println(f"Visiting ${elem.toString}")
      stack.addAll(connections(elem))
    }
    stack.remove(0)
  }

  val solution_1 = 0
  val solution_2 = 0

  (solution_1, solution_2)
