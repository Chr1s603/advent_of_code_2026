package aoc_2026

def get_b_candidates(x_start: Int, y_start: Int, map: Array[String]): Array[(Int, Int)] =
  (for
    x <- x_start until map.head.length
    y <- y_start until map.length
    if map(y)(x) == '#'
  yield (x, y)).toArray

def day_03(): (Int, Int) =
  val map = io.Source.fromResource("day_03.txt").getLines().toArray
  val width = map.head.length
  val height = map.length

  // A ---- B
  // |      |
  // C ---- D
  val tree_a_positions = (for
    y <- map.indices
    x <- map(y).indices
    if map(y)(x) == '#'
  yield (x, y)).toArray

  var squares_found: Int = 0
  var squares_found_ay_by_equal: Int = 0
  for (a_x, a_y) <- tree_a_positions do
    val b_candidates: Array[(Int, Int)] = get_b_candidates(a_x + 1, a_y, map)
    for (b_x, b_y) <- b_candidates do
      val vec = (b_x - a_x, b_y - a_y)
      val c = (a_x - vec._2, a_y + vec._1)
      val d = (c._1 + vec._1, c._2 + vec._2)
      if c._1 < width && d._1 < width && c._2 < height && d._2 < height && c._1 >= 0 && d._1 >= 0 && c._2 >= 0 && d._2 >= 0
      then
        if map(d._2)(d._1) == '#' && map(c._2)(c._1) == '#' then
          if vec._2 == 0 then squares_found_ay_by_equal += 1
          squares_found += 1

  val solution_1 = squares_found_ay_by_equal
  val solution_2 = squares_found

  (solution_1, solution_2)
