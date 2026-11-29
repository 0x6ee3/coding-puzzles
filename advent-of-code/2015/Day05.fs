module Day05

open NUnit.Framework
open Swensen.Unquote
open System.Text.RegularExpressions

let vowels = Regex("(?:.*?[aeiou]){3}", RegexOptions.Compiled)
let twice = Regex("([a-z])\1", RegexOptions.Compiled)
let badwords = Regex("ab|cd|pq|xy", RegexOptions.Compiled)

let isNice (line: string) =
  vowels.IsMatch line && twice.IsMatch line && not (badwords.IsMatch line)

let part1 =
  Strings.Lines >> List.filter isNice >> List.length

let twoLetters = Regex("([a-z]{2}).*\1", RegexOptions.Compiled)
let repeatedLetter = Regex("([a-z])[a-z]\1", RegexOptions.Compiled)

let isNiceTwo (line: string) =
  twoLetters.IsMatch line && repeatedLetter.IsMatch line

let part2 =
  Strings.Lines >> List.filter isNiceTwo >> List.length

[<Test>]
let tests () =
  test <@ isNice "ugknbfddgicrmopn" = true @>
  test <@ isNice "aaa" = true @>
  test <@ isNice "jchzalrnumimnmhp" = false @>
  test <@ isNice "haegwjzuvuyypxyu" = false @>
  test <@ isNice "dvszwmarrgswjxmb" = false @>
  test <@ twoLetters.IsMatch "xyxy" = true @>
  test <@ twoLetters.IsMatch "aabcdefgaa" = true @>
  test <@ twoLetters.IsMatch "aaa" = false @>
  test <@ repeatedLetter.IsMatch "xyx" = true @>
  test <@ repeatedLetter.IsMatch "abcdefeghi" = true @>
  test <@ repeatedLetter.IsMatch "aaa" = true @>
  test <@ repeatedLetter.IsMatch "uurcxstgmygtbstg" = false @>
  test <@ isNiceTwo "qjhvhtzxzqqjkmpb" = true @>
  test <@ isNiceTwo "xxyxx" = true @>
  test <@ isNiceTwo "uurcxstgmygtbstg" = false @>
  test <@ isNiceTwo "ieodomkazucvgmuy" = false @>
