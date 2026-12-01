module Day01

open NUnit.Framework
open Swensen.Unquote

let solve sorter =
  Strings.Lines
  >> List.map int
  >> List.countBy id
  >> sorter
  >> List.take 3
  >> List.map fst
  >> List.reduce (*)

let part1 = solve (List.sortByDescending snd)

let part2 = solve (List.sortBy snd)

[<Test>]
let tests () =
  let input =
    "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76"

  test <@ part1 input = 186276 @>
  test <@ part2 input = 193050 @>
