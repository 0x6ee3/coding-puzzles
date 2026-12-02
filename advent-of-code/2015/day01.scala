def counter(c: Char): Int = c match
  case ')' => -1
  case '(' => 1
  case _   => 0

def day01(): Unit =
  val input = os.read(os.pwd / "inputs" / "day01.txt")
  println("part1: " + input.map(counter).sum)

  val chs = input.scanLeft(0)((n, c) => n + counter(c))
  println("part2: " + chs.indexWhere(_ < 0))
