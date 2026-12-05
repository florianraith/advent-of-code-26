def parse (input: String) : List Nat :=
  input.trimAscii.toString |>.splitOn "\n" |>.filter (· ≠ "") |>.map String.toNat!

def part1 (input : List Nat) : Nat :=
  input.head!

def part2 (input : List Nat) : Nat :=
  input.head!

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 (parse input)}"
  IO.println s!"Part 2: {part2 (parse input)}"
