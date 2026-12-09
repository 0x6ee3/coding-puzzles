module Day06

open NUnit.Framework
open Swensen.Unquote

let parseLine (line: string) : (int * int) array =
  let nums = line |> Commons.SplitBy "-," |> Array.map int
  nums[1..] |> Array.collect (fun n -> [| (nums[0], n); (n, nums[0]) |])

let parse input =
  input
  |> Commons.Lines
  |> Array.collect parseLine
  |> Commons.GroupMap fst snd
  |> Map.ofSeq

let bfs (lights: Map<int, int seq>) (distance: int) (node: int) : Set<int> =
  let mutable seen = set [ node ]
  let mutable nextNodes = set [ node ]

  for _ in 1..distance do
    let nextNodes' = nextNodes |> Seq.collect (fun n -> lights[n]) |> Set.ofSeq
    nextNodes <- Set.difference nextNodes' seen
    seen <- Set.union nextNodes seen

  seen

let part1 input =
  let lights = parse input
  let steps = lights |> Map.count |> System.Math.Sqrt |> int

  lights
  |> Map.filter (fun _ v -> Seq.length v = 2)
  |> Map.keys
  |> Seq.map (bfs lights (steps - 1))
  |> Seq.reduce Set.intersect
  |> Seq.head

let bfsCount (lights: Map<int, int seq>) (start: int) (target: int) : int =
  let mutable seen = set [ start ]
  let mutable nextNodes = set [ start ]
  let mutable distance = 1
  let mutable found = false

  while not found do
    let nextNodes' = nextNodes |> Seq.collect (fun n -> lights[n]) |> Set.ofSeq

    if nextNodes'.Contains target then
      found <- true
    else
      nextNodes <- Set.difference nextNodes' seen
      seen <- Set.union nextNodes seen
      distance <- distance + 1

  distance

let writeLights (path: string) (graph: Map<int, int seq>) =
  let lines =
    seq {
      yield "graph G {"
      yield "  node [shape=circle, label=\"\", width=0.15, style=filled, fillcolor=lightgray];"
      yield "  edge [color=gray];"

      for KeyValue(node, neighbors) in graph do
        for neighbor in neighbors do
          if node < neighbor then
            yield $"  {node} -- {neighbor};"

      yield "  1 [label=\"1 (47,30)\", fillcolor=red, width=0.5];"
      yield "  2 [label=\"2 (29,59)\", fillcolor=red, width=0.5];"
      yield "  3 [label=\"3 (56,35)\", fillcolor=red, width=0.5];"
      yield "  2026 [label=\"2026 (??,??)\", fillcolor=green, width=0.6];"
      yield "}"
    }

  System.IO.File.WriteAllLines(path, lines)

let part2 input =
  let lights = parse input
  // Today we cheat!
  writeLights "day06.dot" lights
  lights.Count

[<Test>]
let tests () =
  test <@ part1 "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3" = 6 @>
