module Day03

open NUnit.Framework
open Swensen.Unquote

let next (x, y) =
  function
  | '^' -> x, y + 1
  | 'v' -> x, y - 1
  | '>' -> x + 1, y
  | '<' -> x - 1, y
  | _ -> failwithf "Unknown move"

let deliveries = Seq.scan next (0, 0)

let part1 = deliveries >> Seq.distinct >> Seq.length

let part2 =
  Seq.indexed
  >> Seq.groupBy (fun (i, _) -> i % 2)
  >> Seq.map snd
  >> Seq.collect (Seq.map snd >> deliveries)
  >> Seq.distinct
  >> Seq.length

[<Test>]
let tests () =
  test <@ part1 ">" = 2 @>
  test <@ part1 "^>v<" = 4 @>
  test <@ part1 "^v^v^v^v^v" = 2 @>
  test <@ part2 "^v" = 3 @>
  test <@ part2 "^>v<" = 3 @>
  test <@ part2 "^v^v^v^v^v" = 11 @>
