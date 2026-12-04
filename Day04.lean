def parse (input: String) : List String :=
  input
  |>.splitOn "\n"
  |>.filter (· ≠ "")

partial def chunks (n : Nat) (list : List α) : List (List α) :=
  if n = 0 || list = []
  then []
  else list.take n :: chunks n (list.drop n)

-- merges two chunks into one possible pattern for both chunks e.g. ['a', 'b', 'c'] ['a', '?', 'd'] => ['a', 'b', 'x']
-- if the pattern is not valid it includes an 'x'
def mergeChunks (as bs : List Char) : List Char :=
  List.zipWith merge as (bs.rightpad (as.length) '?')
  where merge a b := if a == b || a = '?' then b else if b == '?' then a else 'x'

def pattern (n : Nat) (barcode : String) : List Char :=
  barcode.toList
  |> chunks n
  |>.foldl (mergeChunks) (List.replicate n '?')

def shortestInstructions (barcode : String) : Nat :=
  List.range' 1 barcode.length |>.dropWhile (pattern · barcode |>.contains 'x') |>.head!

def part1 (input : List String) :=
  input.map (shortestInstructions) |>.sum

def part2 (input : List String) :=
  String.join input |> shortestInstructions

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 (parse input)}"
  IO.println s!"Part 2: {part2 (parse input)}"
