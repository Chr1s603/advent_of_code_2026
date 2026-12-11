package aoc_2026

def get_min_print_instructions(barcode: String): Int =
  for ilen <- 1 to barcode.length do
    val instruction = Array.fill(ilen)('?')
    var ok = true
    var i = 0

    while ok && i < barcode.length do
      val c = barcode(i)
      val pos = i % ilen

      if c != '?' then
        if instruction(pos) == '?' then
          instruction(pos) = c
        else if instruction(pos) != c then
          ok = false

      i += 1

    if ok then return ilen

  barcode.length

def day_04(): (Int, Int) =
  val barcodes = io.Source.fromResource("day_04.txt").getLines().toList
  val solution_1 = barcodes.map(get_min_print_instructions).sum
  val solution_2 = get_min_print_instructions(barcodes.mkString)

  (solution_1, solution_2)
