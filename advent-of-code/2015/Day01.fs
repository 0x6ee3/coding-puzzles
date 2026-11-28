module Day01

open NUnit.Framework
open Swensen.Unquote

let counter = function
  | '(' -> 1
  | ')' -> -1
  | c -> failwithf "unknown char %c!" c

let part1 =
  Seq.sumBy counter

let part2 =
  Seq.map counter
  >> Seq.scan (+) 0
  >> Seq.findIndex ((>) 0)

[<Test>]
let tests () =
  test <@ part1 "(()(()(" = 3 @>
  test <@ part1 ")())())" = -3 @>
  test <@ part2 "()())" = 5 @>
