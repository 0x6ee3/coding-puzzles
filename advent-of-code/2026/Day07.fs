module Day07

open NUnit.Framework
open Swensen.Unquote

type Instruction =
  | Location of int * int
  | Direction of int * int * string
  | Between of string * string

let parse =
  Commons.Lines
  >> Array.map (fun line ->
    match line with
    | Commons.Scan "%s is at %d,%d" (a, b, c) -> a, Location(int b, int c)
    | Commons.Scan "%s is %d,%d from %s" (a, b, c, d) -> a, Direction(int b, int c, d)
    | Commons.Scan "%s is between %s and %s" (a, b, c) -> a, Between(b, c)
    | _ -> failwithf "invalid input %s" line)

let part1 input =
  let instructions = Map.ofArray (parse input)

  let rec resolve name =
    match instructions[name] with
    | Location(x, y) -> x, y
    | Direction(x, y, b) ->
      let bx, by = resolve b
      x + bx, y + by
    | Between(a, b) ->
      let ax, ay = resolve a
      let bx, by = resolve b
      (ax + bx) / 2, (ay + by) / 2

  let x, y = resolve "SHOVEL"
  sprintf "%d,%d" x y

let part2 input = ""

[<Test>]
let tests () =
  test
    <@
      part1
        "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B"
        =
        "10185,13797"
    @>

  test <@ part2 "" = "" @>
