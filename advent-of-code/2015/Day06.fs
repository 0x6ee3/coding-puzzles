module Day06

open NUnit.Framework
open Swensen.Unquote

type Point = int * int
type Op = int -> int
type Instruction = Point * Point * Op

let instruction on off toggle (line: string) : Instruction =
  match Strings.SplitBy " ," line with
  | [ "turn"; "on"; p1x; p1y; "through"; p2x; p2y ] -> (int p1x, int p1y), (int p2x, int p2y), on
  | [ "turn"; "off"; p1x; p1y; "through"; p2x; p2y ] -> (int p1x, int p1y), (int p2x, int p2y), off
  | [ "toggle"; p1x; p1y; "through"; p2x; p2y ] -> (int p1x, int p1y), (int p2x, int p2y), toggle
  | _ -> failwithf "unknown line format %s" line

let parse on off toggle (input: string) : Instruction list =
  input.Split '\n' |> Array.map (instruction on off toggle) |> Array.toList

let buildBoard instructions =
  let board = Array2D.zeroCreate 1000 1000

  for inst in instructions do
    match inst with
    | (p1x, p1y), (p2x, p2y), op ->
      for x in p1x..p2x do
        for y in p1y..p2y do
          board.[x, y] <- op board.[x, y]

  board

let sum (board: int array2d) = board |> Seq.cast<int> |> Seq.sum

let part1 =
  parse (fun _ -> 1) (fun _ -> 0) (fun i -> if i = 0 then 1 else 0)
  >> buildBoard
  >> sum

let part2 =
  parse (fun i -> i + 1) (fun i -> if i = 0 then 0 else i - 1) (fun i -> i + 2)
  >> buildBoard
  >> sum

[<Test>]
let tests () = test <@ true = true @>
