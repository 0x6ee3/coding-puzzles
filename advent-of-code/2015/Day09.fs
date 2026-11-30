module Day09

open NUnit.Framework
open Swensen.Unquote

type Route = (string * string) * int
type Navi = Map<string * string, int>

let parseLine (line: string) : Route list =
  match Strings.SplitBy " =" line with
  | [ from; "to"; dest; distance ] -> [ (from, dest), int distance; (dest, from), int distance ]
  | _ -> failwithf "invalid line '%s'!" line

let travel (distances: Navi) (route: string list) : int =
  route |> List.pairwise |> List.sumBy (fun cities -> distances.[cities])

let tours input =
  let lines = Strings.Lines input
  let routes = lines |> List.collect parseLine
  let distances = routes |> Map.ofList
  let cities = routes |> List.map (fun ((city, _), _) -> city) |> List.distinct
  cities |> Lists.Permutations |> Seq.map (travel distances)

let part1 = tours >> Seq.min

let part2 = tours >> Seq.max

[<Test>]
let tests () = test <@ true = true @>
