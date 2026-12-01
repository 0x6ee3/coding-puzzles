module CommonsTests

open NUnit.Framework
open Swensen.Unquote
open Commons

[<Test>]
let splitBy () =
  test <@ SplitBy " " "a b c" = [| "a"; "b"; "c" |] @>
  test <@ SplitBy ",;" "a,b;c" = [| "a"; "b"; "c" |] @>
  test <@ SplitBy " " "a  b   c" = [| "a"; "b"; "c" |] @>
  test <@ SplitBy " " " a b " = [| "a"; "b" |] @>
  test <@ SplitBy " " "abc" = [| "abc" |] @>
  test <@ SplitBy " " "   " = [||] @>
  test <@ SplitBy " " "" = [||] @>

[<Test>]
let lines () =
  test <@ Lines "a\nb\nc" = [| "a"; "b"; "c" |] @>
  test <@ Lines "a\n\nb\nc" = [| "a"; "b"; "c" |] @>
  test <@ Lines "\na\nb\n" = [| "a"; "b" |] @>
  test <@ Lines "abc" = [| "abc" |] @>
  test <@ Lines "\n\n" = [||] @>
  test <@ Lines "" = [||] @>

[<Test>]
let isNumber () =
  test <@ IsNumber "123" @>
  test <@ IsNumber "0" @>
  test <@ IsNumber "00123" @>
  test <@ not (IsNumber "abc") @>
  test <@ not (IsNumber "12a3") @>
  test <@ not (IsNumber "-123") @>
  test <@ not (IsNumber "12.3") @>
  test <@ not (IsNumber " 123") @>
  test <@ not (IsNumber "123 ") @>
  test <@ not (IsNumber "") @>
  test <@ not (IsNumber " ") @>

[<Test>]
let permutations () =
  test <@ (Permutations [] |> Seq.toList) = [ [] ] @>
  test <@ (Permutations [ 1 ] |> Seq.toList) = [ [ 1 ] ] @>
  test <@ (Permutations [ 1; 2 ] |> Seq.toList) = [ [ 1; 2 ]; [ 2; 1 ] ] @>

  let expected =
    set [ [ 1; 2; 3 ]; [ 1; 3; 2 ]; [ 2; 1; 3 ]; [ 2; 3; 1 ]; [ 3; 1; 2 ]; [ 3; 2; 1 ] ]

  test <@ (Permutations [ 1; 2; 3 ] |> Set.ofSeq) = expected @>
  test <@ (Permutations [ 1; 2; 3 ] |> Seq.length) = 6 @>
  test <@ (Permutations [ 1..4 ] |> Seq.length) = 24 @>
  test <@ (Permutations [ 1..5 ] |> Seq.length) = 120 @>
  test <@ (Permutations [ 1; 1 ] |> Seq.toList) = [ [ 1; 1 ]; [ 1; 1 ] ] @>

[<Test>]
let repeat () =
  test <@ Repeat 0 ((+) 1) 10 = 10 @>
  test <@ Repeat 1 ((+) 1) 10 = 11 @>
  test <@ Repeat 5 ((+) 1) 10 = 15 @>
  test <@ Repeat 3 ((*) 2) 1 = 8 @>
  test <@ Repeat 3 (fun s -> s + "a") "" = "aaa" @>

[<Test>]
let applyForever () =
  test <@ (ApplyForever ((+) 1) 0 |> Seq.take 5 |> Seq.toList) = [ 1; 2; 3; 4; 5 ] @>
  test <@ (ApplyForever ((*) 2) 1 |> Seq.take 5 |> Seq.toList) = [ 2; 4; 8; 16; 32 ] @>
  test <@ (ApplyForever id 42 |> Seq.take 3 |> Seq.toList) = [ 42; 42; 42 ] @>
  test <@ (ApplyForever ((+) 1) 0 |> Seq.head) = 1 @>

[<Test>]
let existsAny () =
  test <@ ExistsAny [ 1; 2 ] [ 2; 3; 4 ] @>
  test <@ ExistsAny [ 1; 2 ] [ 1; 2 ] @>
  test <@ ExistsAny [ 1 ] [ 1 ] @>
  test <@ not (ExistsAny [ 1; 2 ] [ 3; 4 ]) @>
  test <@ not (ExistsAny [] [ 1; 2 ]) @>
  test <@ not (ExistsAny [ 1; 2 ] []) @>
  test <@ not (ExistsAny ([]: int list) []) @>
  test <@ ExistsAny "aeiou" "hello" @>
  test <@ not (ExistsAny "aeiou" "xyz") @>
