case class Pos(x: Int, y: Int)

def nextDelivery(p: Pos, ch: Char): Pos =
  ch match
    case '^' => Pos(p.x, p.y + 1)
    case 'v' => Pos(p.x, p.y - 1)
    case '>' => Pos(p.x + 1, p.y)
    case '<' => Pos(p.x - 1, p.y)

def runDeliveries(input: Array[Char]): Array[Pos] =
  input.scanLeft(Pos(0, 0))(nextDelivery)

def day03(): Unit =
  val input = os.read(os.pwd / "inputs" / "day03.txt").toCharArray()
  println("part1: " + runDeliveries(input).distinct.length)

  val houses = input.zipWithIndex
    .groupMap((_, i) => i % 2)((ch, _) => ch)
    .values
    .flatMap(runDeliveries)
    .toSet
  println("part2: " + houses.size)
