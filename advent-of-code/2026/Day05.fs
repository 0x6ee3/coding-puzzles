module Day05

open NUnit.Framework
open Swensen.Unquote

type Button =
  | BKSP
  | OCT
  | AtoB of int * int
  | Mult of int
  | Div of int
  | Digit of int

let digit a = int (a - char '0')

let parse (line: string) : Button array =
  line
  |> Commons.SplitBy "[] "
  |> Array.map (fun item ->
    match Seq.toList item with
    | [ 'b'; 'k'; 's'; 'p' ] -> BKSP
    | [ 'o'; 'c'; 't' ] -> OCT
    | [ '*'; a ] -> Mult(digit a)
    | [ '/'; a ] -> Div(digit a)
    | [ a; '-'; '>'; b ] -> AtoB(digit a, digit b)
    | [ a ] -> Digit(digit a)
    | _ -> failwithf "unknown button %s" item)

let press (button: Button) (display: int) : int =
  match button with
  | BKSP -> if display <= 10 then 0 else display / 10
  | OCT -> int (sprintf "%o" display)
  | AtoB(a, b) -> int ((string display).Replace(string a, string b))
  | Mult a -> int display * a
  | Div a -> int display / a
  | Digit a -> if display = 0 then a else display * 10 + a

let threePresses buttons =
  let rec threeButtons (display: int) (presses: int) : int list =
    match presses with
    | 3 -> [ display ]
    | _ ->
      display
      :: List.collect (fun b -> threeButtons (press b display) (presses + 1)) buttons

  threeButtons 0 0

let fourDigits (buttons: Button list) : int list =
  let rec combinations seen pending =
    match pending with
    | [] -> Set.toList seen
    | display :: rest ->
      if display >= 10_000 || Set.contains display seen then
        combinations seen rest
      else
        let next = buttons |> List.map (fun b -> press b display)
        combinations (Set.add display seen) (next @ rest)

  combinations Set.empty [ 0 ]

let part1 input =
  let buttons = parse input |> Array.toList
  let results = threePresses buttons
  results |> List.distinct |> List.sum

let part2 input =
  let buttons = parse input |> Array.toList
  let results = fourDigits buttons
  results |> List.distinct |> List.sum

[<Test>]
let tests () =
  test <@ press (Digit 4) 0 = 4 @>
  test <@ press (Digit 4) 4 = 44 @>
  test <@ press (Mult 11) 0 = 0 @>
  test <@ press (Mult 11) 123 = 1353 @>
  test <@ press (Div 7) 118 = 16 @>
  test <@ press (Div 7) 118 |> press (Div 7) = 2 @>
  test <@ press (AtoB(1, 8)) 101 = 808 @>
  test <@ press OCT 123 = 173 @>
  test <@ press OCT 173 = 255 @>
  test <@ press BKSP 26 = 2 @>
  test <@ press BKSP 2 = 0 @>
  test <@ press (Div 2) 9 |> press (Div 2) = 2 @>
  test <@ part1 "[9] [*9] [/2] [1->9] [oct] [bksp]" = 4268 @>
  test <@ part2 "[9] [*9] [/2] [1->9] [oct] [bksp]" = 35332647 @>
