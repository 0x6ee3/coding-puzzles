module Day11

open NUnit.Framework
open Swensen.Unquote

let areConsecutive (arr: char array) : bool =
  match arr with
  | [| a; b; c |] -> int a = int b - 1 && int b = int c - 1
  | _ -> false

let hasThreeConsecutiveLetters (password: string) =
  Seq.windowed 3 password |> Seq.exists areConsecutive

let hasNoBadChars (password: string) = not (Seqs.ExistsAny "iol" password)

let hasTwoPairs (password: string) =
  Seq.pairwise password
  |> Seq.filter (fun (a, b) -> a = b)
  |> Seq.distinct
  |> Seq.length
  >= 2

let check (password: string) : bool =
  hasThreeConsecutiveLetters password
  && hasNoBadChars password
  && hasTwoPairs password

let next (password: string) : string = "todo"

let part1 (input: string) : string =
  input |> Seqs.ApplyForever next |> Seq.find check

let part2 input = 2

[<Test>]
let tests () =
  test <@ check "hijklmmn" = false @>
  test <@ check "abbceffg" = false @>
  test <@ check "abbcegjk" = false @>
  test <@ check "abcdffaa" = true @>
  test <@ check "ghjaabcc" = true @>
  test <@ next "abcdefgh" = "abcdffaa" @>
  test <@ next "ghijklmn" = "ghjaabcc" @>
