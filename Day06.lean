abbrev Graph := List (Int×(List Int))

def parse (input: String) :=
  input.trimAscii.toString |>.splitOn "\n" |>.filter (· ≠ "")
  |>.map (fun s => match String.splitOn s "-" with
    | [a, b] => (String.toInt! a, b.splitOn "," |>.map String.toInt!)
    | _ => (0, []))

def buildAdjTree : (input : Graph) → List (Int×Int)
  | [] => []
  | (i, js) :: r => js.flatMap (fun j => [(i, j), (j, i)]) ++ buildAdjTree r

def adjList (input : Graph) : Graph :=
  input |> buildAdjTree |>.mergeSort (·.1<·.1)
  |> List.splitBy (·.1 == ·.1)
  |>.map fun xs => (xs[0]!.1, (xs.map (·.2)))

partial def findCenter (graph : Graph) : Int :=
  match graph.partition (·.2.length == 4) with
  | ([center], _) => center.1
  | (centers, edges) =>
      let edgeIdxs := edges.map (·.1)
      findCenter (centers.map (fun (i, js) => (i, js.removeAll (edgeIdxs))))

def part1 (input) :=
  input |> adjList |> findCenter

partial def bfs (y : Int) (path : List (Int×Int)) (seen: List Int) (graph : Graph) : Int :=
  let p := path.filter (!seen.contains ·.1)
  match p.head? with
    | some (x, n) => if x == y then n else bfs y (p.tail ++ (graph.find? (·.1 == x) |>.get!.2).map (fun newX => (newX, n+1))) (x :: seen) graph
    | none => 10000000000 -- should not happen if a solution exists

def candidates (i target : Int) (p : Int×Int) (graph : Graph) : List (Int×Int) :=
  let d := bfs target [(i, 0)] [] graph
  List.range (d.natAbs + 1)
  |>.map (fun n => (d - Int.ofNat n , Int.ofNat n))
  |>.flatMap (fun (x, y) => [(x, y), (-x, y), (x, -y), (-x, -y)])
  |>.map (fun (x, y) => (p.1 + x, p.2 + y))

def part2 (input) :=
  let graph := input |> adjList
  let target := 2026
  let c1 := candidates 1 target (47, 30) graph
  let c2 := candidates 2 target (29, 59) graph
  let c3 := candidates 3 target (56, 35) graph

  -- intersect all possible cordinates with the required distances
  -- the solution is not unique, due to manhatten distances there can be multiple points with the same distance to all three anchros
  -- though i don't care, i got two points and 50/50 guessed the correct one
  c1.filter (c2.contains ·) |>.filter (c3.contains ·)

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 (parse input)}"
  IO.println s!"Part 2: {part2 (parse input)}"
