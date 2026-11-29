module Strings

open System

let Lines (input: string) : string list =
  input.Split '\n' |> Array.filter (fun s -> s.Length <> 0) |> Array.toList

// Splits a string by each char of splitter and removes empty entries
let SplitBy (splitter: string) (line: string) : string list =
  line.Split(splitter |> Seq.toArray, StringSplitOptions.RemoveEmptyEntries)
  |> Array.toList

let IsNumber (str: string) : bool = Seq.forall Char.IsDigit str
