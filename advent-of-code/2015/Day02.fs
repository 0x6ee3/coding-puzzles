module Day02

open System
open NUnit.Framework
open Swensen.Unquote

let parse (input: string) =
  input.Split([| 'x'; '\n' |], StringSplitOptions.RemoveEmptyEntries)
  |> Array.map int
  |> Array.chunkBySize 3
  |> Array.map (
    Array.sort
    >> function
      | [| a; b; c |] -> a, b, c
      | _ -> failwith "Chunk size <> 3!"
  )

let wrap (x, y, z) =
  2 * x * y + 2 * y * z + 2 * z * x + x * y

let ribbon (x, y, z) = x * y * z + 2 * (x + y)

let part1 = parse >> Array.sumBy wrap

let part2 = parse >> Array.sumBy ribbon

[<Test>]
let tests () =
  test <@ wrap (2, 3, 4) = 58 @>
  test <@ wrap (1, 1, 10) = 43 @>
  test <@ ribbon (2, 3, 4) = 34 @>
  test <@ ribbon (1, 1, 10) = 14 @>
  test <@ part1 "2x3x4\n1x1x10" = 58 + 43 @>
  test <@ part2 "2x3x4\n1x1x10" = 34 + 14 @>
