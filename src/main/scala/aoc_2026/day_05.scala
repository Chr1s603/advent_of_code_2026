package aoc_2026

def press_internal(button: String, display: String): String =
  button match
    case d if d.matches("[0-9]") => if display == "0" then d else display + d
    case d if d.startsWith("*") => (display.toInt * d.drop(1).toInt).toString
    case d if d.startsWith("/") => (display.toFloat / d.drop(1).toFloat).floor.toInt.toString
    case d if d.contains("->") => display.replace(d(0), d(3))
    case "oct" => display.toInt.toOctalString
    case "bksp" => if display.length <= 1 then "0" else display.dropRight(1)

def press(button: String, display: String): String =
  val new_display = press_internal(button, display)
  if new_display.length >= 5 then display else new_display

def day_05(): (Int, Int) =
  val button_list = io.Source.fromResource("day_05.txt").mkString.split(' ').
  map(_.replaceAll("[\\[\\]]", ""))

  def generate(n: Int): List[List[String]] =
    if n == 0 then List(Nil)
    else
      button_list.toList.flatMap { button =>
        generate(n - 1).map(button :: _)
      }

  val possible_button_cmds = (1 to 3).toList.flatMap(generate)

  val unique_combinations = possible_button_cmds
    .map(_.foldLeft("0")((display, button) => press(button, display)))
    .toSet + "0"

  val solution_1 = unique_combinations.iterator.map(_.toLong).sum.toInt

  var cache = collection.mutable.HashSet[String]("0")
  var toVisit = collection.mutable.ArrayDeque[String]("0")

  while toVisit.nonEmpty do
    val current = toVisit.removeHead()
    val buttons = generate(1)
    for (btn <- buttons)
      val next_display = press(btn.mkString, current)
      if !cache.contains(next_display) then {
        toVisit.addOne(next_display)
        cache.add(next_display)
      }

  val solution_2 = cache.iterator.map(_.toLong).sum.toInt



  (solution_1, solution_2.toInt)
