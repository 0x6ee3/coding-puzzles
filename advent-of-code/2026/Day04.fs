module Day04

open NUnit.Framework
open Swensen.Unquote

let part1 input = 1

let part2 input = 2

[<Test>]
let tests () =
  // test <@ leastInstructions "???" = 1 @>
  // test <@ leastInstructions "??b?????" = 1 @>
  // test <@ leastInstructions "?rv" = 2 @>
  // test <@ leastInstructions "rgbrgbrgbr" = 3 @>
  // test <@ leastInstructions "rgbr??bg?v??gbrgbr" = 4 @>
  // test <@ leastInstructions "o??v???y" = 5 @>

  // test <@ part1 "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???" = 16 @>
  test <@ part2 "" = 2 @>
