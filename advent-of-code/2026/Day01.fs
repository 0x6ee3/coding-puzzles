module Day01

open NUnit.Framework
open Swensen.Unquote

let solve sorter =
  Commons.Lines
  >> Array.countBy id
  >> sorter
  >> Array.take 3
  >> Array.map (fst >> int)
  >> Array.reduce (*)

let part1 = solve (Array.sortByDescending snd)

let part2 = solve (Array.sortBy snd)

[<Test>]
let tests () =
  let input =
    "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76"

  test <@ part1 input = 186276 @>
  test <@ part2 input = 193050 @>
