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

let deliveries = List.scan next (0, 0)

let part1 = Seq.toList >> deliveries >> List.distinct >> List.length

let part2 =
  Seq.toList
  >> List.indexed
  >> List.groupBy (fun (i, _) -> i % 2)
  >> List.map snd
  >> List.collect (List.map snd >> deliveries)
  >> List.distinct
  >> List.length

[<Test>]
let tests () =
  test <@ part1 ">" = 2 @>
  test <@ part1 "^>v<" = 4 @>
  test <@ part1 "^v^v^v^v^v" = 2 @>
  test <@ part2 "^v" = 3 @>
  test <@ part2 "^>v<" = 3 @>
  test <@ part2 "^v^v^v^v^v" = 11 @>
