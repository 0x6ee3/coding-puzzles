module Day10

open NUnit.Framework
open Swensen.Unquote

let lookAndSay (line: string) : string =
  let result = new System.Text.StringBuilder()
  let mutable prev = char 0
  let mutable repeats = 0

  let append (repeats: int) (prev: char) =
    if repeats > 0 then
      result.Append repeats |> ignore
      result.Append prev |> ignore

  for cur in line do
    if cur <> prev then
      append repeats prev
      prev <- cur
      repeats <- 1
    else
      repeats <- repeats + 1

  append repeats prev
  result.ToString()

let part1 (input: string) : int =
  input |> Commons.Repeat 40 lookAndSay |> String.length

let part2 (input: string) : int =
  input |> Commons.Repeat 50 lookAndSay |> String.length

[<Test>]
let tests () =
  test <@ lookAndSay "1" = "11" @>
  test <@ lookAndSay "11" = "21" @>
  test <@ lookAndSay "21" = "1211" @>
  test <@ lookAndSay "1211" = "111221" @>
  test <@ lookAndSay "111221" = "312211" @>
  test <@ lookAndSay "3113322113" = "132123222113" @>
