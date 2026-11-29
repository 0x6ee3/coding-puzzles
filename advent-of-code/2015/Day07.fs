module Day07

open NUnit.Framework
open Swensen.Unquote

let part1 input =
  let lines = Strings.Lines input
  let wires = Map.empty

  for line in lines do
    match Strings.SplitBy " " line with
    | [ a; "AND"; b; "->"; c ] -> printfn "%s AND %s -> %s" a b c
    | [ a; "OR"; b; "->"; c ] -> printfn "%s OR %s -> %s" a b c
    | [ a; "RSHIFT"; b; "->"; c ] -> printfn "%s RSHIFT %d -> %s" a (int b) c
    | [ a; "LSHIFT"; b; "->"; c ] -> printfn "%s LSHIFT %d -> %s" a (int b) c
    | [ "NOT"; a; "->"; b ] -> printfn "NOT %s -> %s" a b
    | [ a; "->"; b ] when Strings.IsNumber a -> printfn "%d -> %s" (int a) b
    | [ a; "->"; b ] -> printfn "%s -> %s" a b
    | unknown -> failwithf "not implemented: '%A'" unknown

  1

let part2 input = 2

[<Test>]
let tests () =
  test <@ part1 "" = 1 @>
  test <@ part2 "" = 2 @>
