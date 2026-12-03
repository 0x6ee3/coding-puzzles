def wrap(arr: Array[Int]): Int = arr match
  case Array(x, y, z) => 2 * x * y + 2 * y * z + 2 * z * x + x * y
  case _              => 0

def ribbon(arr: Array[Int]): Int = arr match
  case Array(x, y, z) => x * y * z + 2 * (x + y)
  case _              => 0

def day02(): Unit =
  val input = os
    .read(os.pwd / "inputs" / "day02.txt")
    .split(Array('x', '\n'))
    .map(_.toInt)

  println("part1: " + input.sliding(3, 3).map(arr => wrap(arr.sorted)).sum)
  println("part2: " + input.sliding(3, 3).map(arr => ribbon(arr.sorted)).sum)
