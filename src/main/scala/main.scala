import aoc_2026.*

@main
def advent(): Unit =
  val days = Seq(
    () => day_01(),
    () => day_02(),
    () => day_03(),
    //() => day_04(),
    //() => day_05(),
    //() => day_06()
  )

  days.zipWithIndex.foreach { case (solve, i) =>
    val start = System.nanoTime()
    val (part1, part2) = solve()
    val elapsed_ms = (System.nanoTime() - start) / 1e6

    println(f"Day ${i + 1}%02d: Part 1 = $part1, Part 2 = $part2 ($elapsed_ms%.3f ms)")
  }
