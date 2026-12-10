package aoc_2026

def day_01(): (Int, Int) =
  val id_list = io.Source.fromResource("day_01.txt").getLines().map(_.toInt)

  val occurrences = collection.mutable.Map[Int, Int]()
  for (id <- id_list)
    occurrences.update(id, occurrences.getOrElse(id, 0) + 1)

  val sorted_ids_by_occurrence = occurrences.toList.sortBy((_, o) => o).map((id, _) => id)
  val solution_1 = sorted_ids_by_occurrence.takeRight(3).product
  val solution_2 = sorted_ids_by_occurrence.take(3).product

  (solution_1, solution_2)
