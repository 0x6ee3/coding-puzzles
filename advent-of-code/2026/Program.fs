open AoC

let puzzles =
  [
    // puzzle 1 Day01.tests Day01.part1 Day01.part2 "Dusty Shed"
    // puzzle 2 Day02.tests Day02.part1 Day02.part2 "Fulminating Farmland"
    // puzzle 3 Day03Tests.tests Day03.part1 Day03.part2 "Foggy Forest"
    // puzzle 4 Day04.tests Day04.part1 Day04.part2 "Perilous Pier"
    // puzzle 5 Day05.tests Day05.part1 Day05.part2 "Rhythmic Factory"
    // puzzle 6 Day06.tests Day06.part1 Day06.part2 "Obscured Airfield"
    // puzzle 7 Day07.tests Day07.part1 Day07.part2 "Lava Flows"
    puzzle 8 Day08.tests Day08.part1 Day08.part2 "Word Pass"
    // puzzle 9 Day09.tests Day09.part1 Day09.part2 "Peaceful Parlor"
    // puzzle 10 Day10.tests Day10.part1 Day10.part2 "Icy Expanse"
    // puzzle 11 Day11.tests Day11.part1 Day11.part2 "Sprawling Warehouse"
    // puzzle 12 Day12.tests Day12.part1 Day12.part2 ""
  ]

puzzles |> List.iter solve
