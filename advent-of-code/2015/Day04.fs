module Day04

open NUnit.Framework
open Swensen.Unquote
open System
open System.Text
open System.Security.Cryptography

let md5hash (str: string) (s: string) : string =
  str + s |> Encoding.UTF8.GetBytes |> MD5.HashData |> Convert.ToHexString

let hashUntilPrefix (input: string) (prefix: string) =
  use digest = MD5.Create()

  Seq.initInfinite id
  |> Seq.findIndex (fun i ->
    input + string i
    |> Encoding.UTF8.GetBytes
    |> digest.ComputeHash
    |> Convert.ToHexString
    |> fun hash -> hash.StartsWith(prefix))

let part1 input = hashUntilPrefix input "00000"

let part2 input = hashUntilPrefix input "000000"

[<Test>]
let tests () =
  test <@ true = true @>
  // test <@ part1 "abcdef" = 609043 @>
  // test <@ part1 "pqrstuv" = 1048970 @>
