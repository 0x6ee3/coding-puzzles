module Day11

open NUnit.Framework
open Swensen.Unquote

type Instruction =
  | Add of int64
  | AddIfGt of int64 * int64
  | AddIfLt of int64 * int64
  | Sub of int64
  | SubIfGt of int64 * int64
  | SubIfLt of int64 * int64

let parse =
  Commons.Lines
  >> Array.map (fun line ->
    match line with
    | Commons.Scan "acc = acc + %d" a -> Add a
    | Commons.Scan "acc = acc + %d if acc > %d" (a, b) -> AddIfGt(a, b)
    | Commons.Scan "acc = acc + %d if acc < %d" (a, b) -> AddIfLt(a, b)
    | Commons.Scan "acc = %d - acc" a -> Sub a
    | Commons.Scan "acc = %d - acc if acc > %d" (a, b) -> SubIfGt(a, b)
    | Commons.Scan "acc = %d - acc if acc < %d" (a, b) -> SubIfLt(a, b)
    | _ -> failwithf "invalid input %s" line)

let instruct (acc: int64) (ins: Instruction) : int64 =
  match ins with
  | Add a -> acc + a
  | AddIfGt(a, b) -> if acc > b then acc + a else acc
  | AddIfLt(a, b) -> if acc < b then acc + a else acc
  | Sub a -> a - acc
  | SubIfGt(a, b) -> if acc > b then a - acc else acc
  | SubIfLt(a, b) -> if acc < b then a - acc else acc

let part1 = parse >> Array.fold instruct 2026

let part2 input = 0

[<Test>]
let tests () =
  let testInput =
    "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359"

  test <@ part1 testInput = 3545 @>
  // test <@ part2 testInput = 40 @>
