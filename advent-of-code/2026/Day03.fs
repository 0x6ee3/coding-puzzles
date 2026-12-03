module Day03

let parse (input: string) =
  let lines = Commons.Lines input
  let size = lines.Length
  let trees = Array2D.init size size (fun x y -> lines[y][x] = '#')
  trees, size

let isSquare (forest: bool array2d) x y s tilt =
  forest.[x + tilt, y]
  && forest.[x + s, y + tilt]
  && forest.[x, y + s - tilt]
  && forest.[x + s - tilt, y + s]

let countSquares allowTilt input =
  let forest, size = parse input
  let mutable count = 0

  for y in 0 .. size - 2 do
    for x in 0 .. size - 2 do
      let maxS = min (size - 1 - x) (size - 1 - y)

      for s in 1..maxS do
        let maxTilt = if allowTilt then s - 1 else 0

        for tilt in 0..maxTilt do
          if isSquare forest x y s tilt then
            count <- count + 1

  count

let part1 = countSquares false

let part2 = countSquares true
