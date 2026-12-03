import java.security.MessageDigest
import java.util.HexFormat

val digest = MessageDigest.getInstance("MD5")
val hexer = HexFormat.of()
def md5(str: String, suffix: String): String =
  val bytes = digest.digest((str + suffix).getBytes)
  hexer.formatHex(bytes)

def hashUntilPrefix(input: String, prefix: String) =
  Iterator
    .from(0)
    .indexWhere(p => md5(input, p.toString()).startsWith(prefix))

def day04(): Unit =
  val input = os.read(os.pwd / "inputs" / "day04.txt")
  println("part1: " + hashUntilPrefix(input, "00000"))
  println("part2: " + hashUntilPrefix(input, "000000"))
