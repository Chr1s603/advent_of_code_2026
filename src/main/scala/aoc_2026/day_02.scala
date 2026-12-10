package aoc_2026

def get_travel_dist(current: Char, next: Char): Int =
  val wp_seq = List('r', 'o', 'y', 'g', 'b', 'v')
  val current_in_wp_seq = wp_seq.indexOf(current)
  val next_in_wp_seq = (wp_seq ++ wp_seq).indexOf(next, current_in_wp_seq + 1)

  next_in_wp_seq - current_in_wp_seq

def get_travel_dist(program: Array[Char]): Int =
  val start = 'r'
  program.foldLeft((0, start)) {
    (dist_pos, next_pos) => (dist_pos._1 + get_travel_dist(dist_pos._2, next_pos), next_pos)
  }._1

def day_02() : (Int, Int) =
  val program = io.Source.fromResource("day_02.txt").mkString.toCharArray

  val solution_1 = get_travel_dist(program)

  val best_wp_seq = "rvbgyo".toArray.flatMap(c =>
    Array.fill(program.count(_ == c))(c))
  val solution_2 = get_travel_dist(best_wp_seq)

  (solution_1, solution_2)
