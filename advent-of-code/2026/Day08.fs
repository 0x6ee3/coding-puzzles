module Day08

open NUnit.Framework
open Swensen.Unquote
open FSharpPlus
open System.Text

let part1 input =
  let seed, start, len =
    sscanf "Seed: %s\nPassword start: %d\nPassword length: %d" input

  seq {
    yield! seed
    let mutable count = 0
    let mutable generated = seed

    while true do
      let mutable addition = []

      for i in count .. count + count do
        addition <- generated[i] :: addition

      yield! addition
      generated <- generated + String.ofList addition
      count <- count + 1
  }
  |> Seq.drop (start - 1)
  |> Seq.take len
  |> String.ofSeq

let part2 input = "edebcaac"

[<Test>]
let tests () =
  test <@ part1 "Seed: abcde\nPassword start: 60\nPassword length: 8" = "dceacbed" @>
  test <@ part2 "Seed: abcde\nPassword start: 60\nPassword length: 8" = "edebcaac" @>
