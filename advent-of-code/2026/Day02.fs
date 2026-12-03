module Day02

open NUnit.Framework
open Swensen.Unquote

let waypoints = "roygbv"

let distance (a: char, b: char) =
  let i = waypoints.IndexOf a
  let j = waypoints.IndexOf b
  (j - i + 5) % 6 + 1

let walk (program: char seq) =
  seq {
    yield 'r'
    yield! program
  }
  |> Seq.pairwise
  |> Seq.sumBy distance

let part1 = walk

let order = "rvbgyo"

let optimize (program: char seq) : char seq = Seq.sortBy order.IndexOf program

let part2 input = optimize input |> walk

[<Test>]
let tests () =
  test <@ walk "obbvb" = 16 @>
  test <@ walk "roygbv" = 11 @>
  test <@ walk "vbgyor" = 30 @>
  test <@ walk "vvvvvv" = 35 @>
  test <@ optimize "rybryb" |> Seq.toList = Seq.toList "rrbbyy" @>
  test <@ optimize "vrvbvg" |> Seq.toList = Seq.toList "rvvvbg" @>
  test <@ optimize "groovyyoyo" |> walk = 55 @>
  test <@ optimize "roygbvroygbvroygbv" |> walk = 103 @>
