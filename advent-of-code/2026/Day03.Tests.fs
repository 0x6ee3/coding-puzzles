module Day03Tests

open NUnit.Framework
open Swensen.Unquote
open Day03

let sq1a =
  "#...#
.....
.....
.....
#...#"

let sq1b =
  ".#..#
.....
.....
.#..#
....."

// x = 1, y = 0
// s = 1..3

let sq1c =
  ".....
.....
.##..
.##..
....."

let sq1d =
  "#.###
.##.#
##.##
.#.#.
.##.#"

let sq2a =
  "#..#
.##.
.##.
#..#"

let sq2b =
  "#...#
.....
..#.#
.....
#.#.#"

let sq2c =
  "#...#..
.......
..#...#
.......
#...#..
.......
..#...#"

let sq2d =
  ".##..
.##.#
.....
#.##.
..##."

let sq5 =
  "#.#.#
.....
#.#.#
.....
#.#.#"

let sq30 =
  "#####
#####
#####
#####
#####"

let tilt5a =
  "#...#
.....
.....
.....
#...#"

let tilt5b =
  ".#...
....#
.....
#....
...#."

let tilt5c =
  "..#..
.....
#...#
.....
..#.."

let tilt5d =
  "...#.
#....
.....
....#
.#..."

let tiltq5 =
  "#.###
.##.#
##.##
.#.#.
.##.#"

let tiltLarge6a =
  "#..#..#
.......
.......
#..#..#
.......
.......
#..#..#"

let tiltLarge6b =
  "..#....
....#..
.#....#
...#...
#....#.
..#....
....#.."

let tiltq196 =
  "#######
#######
#######
#######
#######
#######
#######"

[<Test>]
let tests () =
  test <@ part1 sq1a = 1 @>
  test <@ part1 sq1b = 1 @>
  test <@ part1 sq1c = 1 @>
  test <@ part1 sq1d = 1 @>
  test <@ part1 sq2a = 2 @>
  test <@ part1 sq2b = 2 @>
  test <@ part1 sq2c = 2 @>
  test <@ part1 sq2d = 2 @>
  test <@ part1 sq5 = 5 @>
  test <@ part1 sq30 = 30 @>
  test <@ part2 tilt5a = 1 @>
  test <@ part2 tilt5b = 1 @>
  test <@ part2 tilt5c = 1 @>
  test <@ part2 tilt5d = 1 @>
  test <@ part2 tiltq5 = 5 @>
  test <@ part2 tiltLarge6a = 6 @>
  test <@ part2 tiltLarge6b = 6 @>
  test <@ part2 tiltq196 = 196 @>
