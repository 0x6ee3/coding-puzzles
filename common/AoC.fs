module AoC

open System.IO

type Puzzle =
  {
    Day: int
    Test: unit -> unit
    Part1: string -> string
    Part2: string -> string
  }

let puzzle day tests part1 part2 =
  {
    Day = day
    Test = tests
    Part1 = part1 >> string
    Part2 = part2 >> string
  }

let solve puzzle =
  printfn "\n== Day %02d ==" puzzle.Day

  puzzle.Test()
  printfn "Tests: passed"

  let file = sprintf "day%02d.txt" puzzle.Day
  let input = File.ReadAllText(Path.Combine("inputs", file)).Trim()

  printfn "Part 1: %s" (puzzle.Part1 input)
  printfn "Part 2: %s" (puzzle.Part2 input)
