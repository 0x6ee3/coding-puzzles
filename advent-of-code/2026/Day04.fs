module Day04

open NUnit.Framework
open Swensen.Unquote

// let shortestBarcode (line: string) : int =
//   seq {
//     for size in 1 .. line.Length do
//       let valid =
//         seq {
//           for offset in 0 .. size - 1 do
//             let chars =
//               line
//               |> Seq.mapi (fun i ch -> if i % size = offset then Some ch else None)
//               |> Seq.choose id

//             let distinctChars = Set chars - Set "?"
//             yield distinctChars.Count
//         }
//         |> Seq.forall (fun s -> s <= 1)

//       if valid then
//         yield size
//   }
//   |> Seq.head

let shortestBarcode (line: string) : int =
  seq { 1 .. line.Length }
  |> Seq.find (fun size ->
    line
    |> Seq.indexed
    |> Seq.filter (fun (_, ch) -> ch <> '?')
    |> Seq.groupBy (fun (i, _) -> i % size)
    |> Seq.forall (fun (_, chars) -> chars |> Seq.map snd |> Seq.distinct |> Seq.length <= 1))

let part1 = Commons.Lines >> Array.sumBy shortestBarcode

let part2 = Commons.Lines >> String.concat "" >> shortestBarcode

[<Test>]
let tests () =
  test <@ shortestBarcode "???" = 1 @>
  test <@ shortestBarcode "??b?????" = 1 @>
  test <@ shortestBarcode "?rv" = 2 @>
  test <@ shortestBarcode "rgbrgbrgbr" = 3 @>
  test <@ shortestBarcode "o??v???y" = 5 @>
  test <@ shortestBarcode "rro???g?g?????r???????g???yy?v?o???vb?g???y??v?or????r?o????????r??v?r" = 16 @>

  test <@ part1 "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???" = 16 @>

  test
    <@ part2 "rro??\n?g\n?g???\n??r?????\n??g?\n??\nyy?v?o\n???v\nb?g??\n?y??v?or\n????r?o\n??\n?????\n?r??v?r" = 16 @>
