module AoC

open System.IO

type Puzzle =
  {
    Day: int
    Test: unit -> unit
    Part1: string -> string
    Part2: string -> string
    Name: string
  }

let puzzle day tests part1 part2 name =
  {
    Day = day
    Test = tests
    Part1 = part1 >> string
    Part2 = part2 >> string
    Name = name
  }

let solve puzzle =
  printfn "--- Day %d: %s ---" puzzle.Day puzzle.Name

  puzzle.Test()
  printfn "Tests passed."

  let file = sprintf "day%02d.txt" puzzle.Day
  let input = File.ReadAllText(Path.Combine("inputs", file)).Trim()

  printfn $"Part 1: {puzzle.Part1 input}"
  printfn $"Part 2: {puzzle.Part2 input}\n"
