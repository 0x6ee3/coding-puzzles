module Day07

open NUnit.Framework
open Swensen.Unquote
open Microsoft.Z3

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

type Point = { x: RealExpr; y: RealExpr }

let part2 input =
  use ctx = new Context()
  use solver = ctx.MkSolver()
  let instructions = parse input

  let point name =
    {
      x = ctx.MkRealConst $"{name}_x"
      y = ctx.MkRealConst $"{name}_y"
    }

  for a, ins in instructions do
    let a = point a

    match ins with
    | Location(x, y) ->
      solver.Assert(ctx.MkEq(a.x, ctx.MkInt x))
      solver.Assert(ctx.MkEq(a.y, ctx.MkInt y))
    | Direction(dx, dy, b) ->
      let b = point b
      solver.Assert(ctx.MkEq(a.x, ctx.MkAdd(b.x, ctx.MkInt dx)))
      solver.Assert(ctx.MkEq(a.y, ctx.MkAdd(b.y, ctx.MkInt dy)))
    | Between(b, c) ->
      let b = point b
      let c = point c
      solver.Assert(ctx.MkEq(ctx.MkMul(ctx.MkInt 2, a.x), ctx.MkAdd(b.x, c.x)))
      solver.Assert(ctx.MkEq(ctx.MkMul(ctx.MkInt 2, a.y), ctx.MkAdd(b.y, c.y)))

  match solver.Check() with
  | Status.SATISFIABLE ->
    let realShovel = point "X"
    let x = solver.Model.Evaluate realShovel.x
    let y = solver.Model.Evaluate realShovel.y
    sprintf "%O,%O" x y
  | Status.UNSATISFIABLE -> "UNSATISFIABLE"
  | _ -> $"UNKNOWN: {solver.ReasonUnknown}"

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
