import Std.Data.HashSet
open Std

def parse (input: String) : List String :=
  input |>.splitOn "\n" |>.filter (· ≠ "")

def pairs (input : List α) : List (α × α) :=
  input.flatMap (fun a => input.map (fun b => (a, b)))

def treePositions (input : List String) : List (Int × Int) :=
  input.zipIdx.flatMap (fun (row, y) => (row.toList.zipIdx).filterMap (fun (c, x) => if c = '#' then some (x, y) else none))

def spansSquare (edge : (Int×Int)×(Int×Int)) (trees : HashSet (Int×Int)) (allowRotation : Bool): Bool :=
  let ((x1, y1), (x2, y2)) := edge
  let dx := x2 - x1
  let dy := y2 - y1
  dx < 0 && dy <= 0 && (allowRotation || dy = 0)
  && trees.contains (x1 - dy, y1 + dx)
  && trees.contains (x2 - dy, y2 + dx)

def part1 (input : List String) : Nat :=
  let trees := treePositions input
  let treesSet := HashSet.ofList trees -- way faster than using list lookup
  trees |> pairs |>.filter (spansSquare · treesSet false) |>.length

def part2 (input : List String) : Nat :=
  let trees := treePositions input
  let treesSet := HashSet.ofList trees
  trees |> pairs |>.filter (spansSquare · treesSet true) |>.length

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd

  IO.println s!"Part 1: {part1 (parse input)}"
  IO.println s!"Part 2: {part2 (parse input)}"
