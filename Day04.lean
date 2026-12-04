def parse (input: String) : List String :=
  input |>.splitOn "\n" |>.filter (· ≠ "")

partial def chunks (n : Nat) (list : List α) : List (List α) :=
  if n == 0 || list.isEmpty
  then []
  else list.take n :: chunks n (list.drop n)

-- merges two chunks into one pattern for both chunks e.g. ['a', 'b', '?'] ['a', '?', '?'] => ['a', 'b', '?']
def mergeChunks (as bs : List Char) : Option (List Char) :=
  List.zipWith merge as (bs.rightpad as.length '?') |>.mapM id
  where merge a b := if a == b || a == '?' then some b else if b == '?' then some a else none

def pattern (n : Nat) (barcode : String) : Option (List Char) :=
  barcode.toList
  |> chunks n
  |>.foldlM mergeChunks (List.replicate n '?')

def shortestInstructions (barcode : String) : Nat :=
  List.range' 1 barcode.length |>.find? (pattern · barcode |>.isSome) |>.get!

def part1 (input : List String) : Nat :=
  input.map shortestInstructions |>.sum

def part2 (input : List String) : Nat :=
  String.join input |> shortestInstructions

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 (parse input)}"
  IO.println s!"Part 2: {part2 (parse input)}"
