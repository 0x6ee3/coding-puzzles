module Day07

open NUnit.Framework
open Swensen.Unquote

type Gate =
  | WIRE of string
  | NOT of string
  | INC of string
  | LSHIFT of string * int
  | RSHIFT of string * int
  | OR of string * string
  | AND of string * string

type WireMap = Map<string, uint16>
type GateMap = Map<string, Gate>

let parse (lines: string array) : (WireMap * GateMap) =
  let mutable wires: WireMap = Map.empty
  let mutable gates: GateMap = Map.empty

  for line in lines do
    match Commons.SplitBy " " line with
    | [| a; "->"; b |] when Commons.IsNumber a -> wires <- wires.Add(b, uint16 a)
    | [| a; "->"; b |] -> gates <- gates.Add(b, WIRE a)
    | [| "NOT"; a; "->"; b |] -> gates <- gates.Add(b, NOT a)
    | [| a; "LSHIFT"; b; "->"; c |] -> gates <- gates.Add(c, LSHIFT(a, int b))
    | [| a; "RSHIFT"; b; "->"; c |] -> gates <- gates.Add(c, RSHIFT(a, int b))
    | [| a; "OR"; b; "->"; c |] -> gates <- gates.Add(c, OR(a, b))
    | [| "1"; "AND"; b; "->"; c |] -> gates <- gates.Add(c, INC b)
    | [| a; "AND"; b; "->"; c |] -> gates <- gates.Add(c, AND(a, b))
    | unknown -> failwithf "not implemented: '%A'" unknown

  if wires.Count + gates.Count < lines.Length then
    failwithf "invalid input, duplicate wires or gates! wires %d gates %d input %d" wires.Count gates.Count lines.Length

  wires, gates

let apply (wires: WireMap, gates: GateMap) : WireMap =
  let mutable wires, gates = wires, gates

  while not gates.IsEmpty do
    for gate in gates do
      match gate.Key, gate.Value with
      | b, WIRE a ->
        if wires.ContainsKey a then
          wires <- wires.Add(b, wires[a])
          gates <- gates.Remove b
      | b, NOT a ->
        if wires.ContainsKey a then
          wires <- wires.Add(b, ~~~wires[a])
          gates <- gates.Remove b
      | b, INC a ->
        if wires.ContainsKey a then
          wires <- wires.Add(b, wires[a] &&& uint16 1)
          gates <- gates.Remove b
      | c, RSHIFT(a, b) ->
        if wires.ContainsKey a then
          wires <- wires.Add(c, wires[a] >>> b)
          gates <- gates.Remove c
      | c, LSHIFT(a, b) ->
        if wires.ContainsKey a then
          wires <- wires.Add(c, wires[a] <<< b)
          gates <- gates.Remove c
      | c, OR(a, b) ->
        if wires.ContainsKey a && wires.ContainsKey b then
          wires <- wires.Add(c, wires[a] ||| wires[b])
          gates <- gates.Remove c
      | c, AND(a, b) ->
        if wires.ContainsKey a && wires.ContainsKey b then
          wires <- wires.Add(c, wires[a] &&& wires[b])
          gates <- gates.Remove c

  wires

let part1 input =
  let wires, gates = input |> Commons.Lines |> parse
  let wires' = apply (wires, gates)
  wires'["a"]

let part2 input =
  let wires, gates = input |> Commons.Lines |> parse
  let wires' = apply (wires, gates)
  let wires'' = apply (wires.Add("b", wires'["a"]), gates)
  wires''["a"]

[<Test>]
let tests () =
  let input =
    """123 -> x
456 -> y
x AND y -> d
x OR y -> e
x LSHIFT 2 -> f
y RSHIFT 2 -> g
NOT x -> h
NOT y -> i"""

  let expected =
    Map<string, uint16>
      [
        "d", uint16 72
        "e", uint16 507
        "f", uint16 492
        "g", uint16 114
        "h", uint16 65412
        "i", uint16 65079
        "x", uint16 123
        "y", uint16 456
      ]

  let wires = input |> Commons.Lines |> parse |> apply

  for ex in expected do
    if not (wires.ContainsKey ex.Key) then
      failwithf "wires is missing key %s!" ex.Key

    if ex.Value <> wires[ex.Key] then
      failwithf "wires[%s] has wrong value %d, expected %d!" ex.Key wires[ex.Key] ex.Value
