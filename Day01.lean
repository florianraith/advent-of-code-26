def parse (input: String) : List Nat :=
  input
  |>.splitOn "\n"
  |>.filter (· ≠ "")
  |>.map String.toNat!

def part1 (input : String) : Nat :=
  parse input
  |>.mergeSort (· > ·)
  |>.splitBy (· == ·)
  |>.mergeSort (·.length > ·.length)
  |>.take 3
  |>.map List.head!
  |>.prod

def part2 (input : String) : Nat :=
  parse input
  |>.mergeSort (· > ·)
  |>.splitBy (· == ·)
  |>.mergeSort (·.length < ·.length)
  |>.take 3
  |>.map List.head!
  |>.prod

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 input}"
  IO.println s!"Part 2: {part2 input}"

-- #eval parse "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76\n"
