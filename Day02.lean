def path : List Char := "roygbv".toList

def distance : Char × Char → Int
   | (fr, to) => (path.idxOf to - path.idxOf fr - 1) % 6  + 1

def part1 (input : List Char) : Int :=
  'r' :: input
  |>.zip input
  |>.map distance
  |>.sum

def cartesian (input : List Char) : List (Char × Char) :=
  (input).flatMap (fun a => input.map (fun b => (a, b)))

-- sorts the input transitions into a valid route e.g. [(c, b), (a, c), (b, a)] to [(a, c), (c, b), (b, a)]
partial def sortTransitions (input route: List (Char×Char)): List (Char×Char) :=
  match input.head? with
  | none => route.reverse
  | some _ => match input.find? (·.1 = (route.head?.map (·.2)).getD 'r') with
    | none => route.reverse
    | some trans => sortTransitions (input.removeAll route) (trans :: route)

-- sums the distance of all switches between waypoints e.g. r -> g -> b
def switches (input : List Char) : Int :=
  'r' :: input
  |>.eraseDups
  |>.mergeSort (path.idxOf · < path.idxOf ·)
  |> cartesian
  |>.filter (fun (a, b) => a != b) -- we only care about waypoint switches, not repeats
  |>.filter (input.contains 'r' || ·.2 != 'r') -- filter out transitions to 'r' if it wasn't part of the original input
  |>.splitBy (·.1 == ·.1) -- produce all possible transitions grouped by their start e.g. [r->{g,b}, g->{r,b}, b->{r,g}]
  |>.map (fun trans => (trans.maxOn? (distance ·)).get!) -- only keep the best transitions in each group e.g. [r->b, g->r, b->g]
  |> (sortTransitions · []) -- sort transitions to a valid route
  |>.dropLast -- drop the last transition which would create a ring
  |>.map distance
  |>.sum

-- sums the distance of all waypoint repeats e.g. r -> r -> ... -> r
def repeats (input : List Char) : Int :=
  'r' :: input
  |>.eraseDups
  |>.map (fun x => ((('r' :: input).count x : Int) - 1) * 6) -- count stays for each waypoint and multiply by 6
  |>.sum

def part2 (input : List Char) : Int :=
  repeats input + switches input

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 input.toList}"
  IO.println s!"Part 2: {part2 input.toList}"
