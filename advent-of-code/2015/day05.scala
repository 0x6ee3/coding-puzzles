//> using scala 3.10.1
//> using toolkit 0.9.2

val vowels = "(.*?[aeiou]){3}".r.unanchored
val twice = "([a-z])\\1".r.unanchored
val badWords = "ab|cd|pq|xy".r.unanchored
val twoLetters = "([a-z]{2}).*\\1".r.unanchored
val repeatedLetter = "([a-z])[a-z]\\1".r.unanchored

def isNice(input: String): Boolean =
  vowels.matches(input) && twice.matches(input) && !badWords.matches(input)

def isNiceTwo(input: String): Boolean =
  twoLetters.matches(input) && repeatedLetter.matches(input)

@main
def day05(): Unit =
  val input = os.read(os.pwd / "inputs" / "day05.txt").split("\n")
  println("part1: " + input.filter(isNice).length)
  println("part2: " + input.filter(isNiceTwo).length)
