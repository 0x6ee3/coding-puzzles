module Day09

open NUnit.Framework
open Swensen.Unquote

type Route = (string * string) * int
type Navi = Map<string * string, int>

let parseLine (line: string) : Route array =
  match Commons.SplitBy " =" line with
  | [| from; "to"; dest; distance |] -> [| (from, dest), int distance; (dest, from), int distance |]
  | _ -> failwithf "invalid line '%s'!" line

let travel (distances: Navi) (route: string list) : int =
  route |> List.pairwise |> List.sumBy (fun cities -> distances.[cities])

let tours input =
  let lines = Commons.Lines input
  let routes = lines |> Array.collect parseLine
  let distances = routes |> Map.ofArray
  let cities = routes |> Array.map (fun ((city, _), _) -> city) |> Array.distinct
  cities |> Array.toList |> Commons.Permutations |> Seq.map (travel distances)

let part1 = tours >> Seq.min

let part2 = tours >> Seq.max

[<Test>]
let tests () = test <@ true = true @>
