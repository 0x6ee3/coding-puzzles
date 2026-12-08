open AoC

let puzzles =
  [
    puzzle 1 Day01.tests Day01.part1 Day01.part2 "Not Quite Lisp"
    puzzle 2 Day02.tests Day02.part1 Day02.part2 "I Was Told There Would Be No Math"
    puzzle 3 Day03.tests Day03.part1 Day03.part2 "Perfectly Spherical Houses in a Vacuum"
    puzzle 4 Day04.tests Day04.part1 Day04.part2 "The Ideal Stocking Stuffer"
    puzzle 5 Day05.tests Day05.part1 Day05.part2 "Doesn't He Have Intern-Elves For This?"
    puzzle 6 Day06.tests Day06.part1 Day06.part2 "Probably a Fire Hazard"
    puzzle 7 Day07.tests Day07.part1 Day07.part2 "Some Assembly Required"
    puzzle 8 Day08.tests Day08.part1 Day08.part2 "Matchsticks"
    puzzle 9 Day09.tests Day09.part1 Day09.part2 "All in a Single Night"
    puzzle 10 Day10.tests Day10.part1 Day10.part2 "Elves Look, Elves Say"
    // puzzle 11 Day11.tests Day11.part1 Day11.part2 ""
    // puzzle 12 Day12.tests Day12.part1 Day12.part2 ""
    // puzzle 13 Day13.tests Day13.part1 Day13.part2 ""
    // puzzle 14 Day14.tests Day14.part1 Day14.part2 ""
    // puzzle 15 Day15.tests Day15.part1 Day15.part2 ""
    // puzzle 16 Day16.tests Day16.part1 Day16.part2 ""
    // puzzle 17 Day17.tests Day17.part1 Day17.part2 ""
    // puzzle 18 Day18.tests Day18.part1 Day18.part2 ""
    // puzzle 19 Day19.tests Day19.part1 Day19.part2 ""
    // puzzle 20 Day20.tests Day20.part1 Day20.part2 ""
    // puzzle 21 Day21.tests Day21.part1 Day21.part2 ""
    // puzzle 21 Day21.tests Day21.part1 Day21.part2 ""
    // puzzle 22 Day22.tests Day22.part1 Day22.part2 ""
    // puzzle 22 Day22.tests Day22.part1 Day22.part2 ""
    // puzzle 23 Day23.tests Day23.part1 Day23.part2 ""
    // puzzle 24 Day24.tests Day24.part1 Day24.part2 ""
    // puzzle 25 Day25.tests Day25.part1 Day25.part2 ""
  ]

puzzles |> List.iter solve
