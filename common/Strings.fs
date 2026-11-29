module Strings

let Lines (input: string): string list =
  input.Split '\n' |> Array.toList
