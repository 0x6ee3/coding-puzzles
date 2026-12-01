module Day08

open NUnit.Framework
open Swensen.Unquote
open System.Text.RegularExpressions

let count (line: string) : int =
  line.Length - ((Regex.Unescape line).Length - 2)

let part1 = Commons.Lines >> Array.sumBy count

let encodeAndCount (line: string) : int =
  line.Replace("\\", "\\\\").Replace("\"", "\\\"").Length - (line.Length - 2)

let part2 = Commons.Lines >> Array.sumBy encodeAndCount

[<Test>]
let tests () =
  test <@ count "\"\"" = 2 @>
  test <@ count "\"abc\"" = 2 @>
  test <@ count "\"aaa\\\"aaa\"" = 3 @>
  test <@ count "\"\\x27\"" = 5 @>
  test <@ encodeAndCount "\"\"" = 4 @>
  test <@ encodeAndCount "\"abc\"" = 4 @>
  test <@ encodeAndCount "\"aaa\\\"aaa\"" = 6 @>
  test <@ encodeAndCount "\"\\x27\"" = 5 @>
