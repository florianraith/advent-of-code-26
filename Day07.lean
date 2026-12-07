def Int.abs (x : Int) : Int := if x < 0 then -x else x

inductive Tok where
  | coord (x y : Int)
  | id (s : String)
  | is
  | from
  | at
  | between
  deriving Repr, BEq

partial def tok (input : List Char) : Option (List Tok) :=
  let (t, r) := input.span (·!=' ')
  match String.ofList t with
  | "" => some []
  | "is" => (Tok.is :: ·) <$> tok r.tail
  | "at" => (Tok.at :: ·) <$> tok r.tail
  | "from" => (Tok.from :: ·) <$> tok r.tail
  | "between" | "and" => (Tok.between :: ·) <$> tok r.tail
  | s => if s.contains ','
        then match s.splitOn "," |>.map (·.replace "+" "" |> String.toInt!) with
        | [x, y] => (Tok.coord x y :: ·) <$> tok r.tail
        | _ => none
        else (Tok.id s :: ·) <$> tok r.tail

def parse (input: String) : List (List Tok) :=
  input.trimAscii.toString |>.splitOn "\n" |>.mapM (·.toList |> tok ) |>.get!

-- partial def find (target : String) (ins : List (List Tok)) : Option (Int×Int) :=
--   match ins.find? (·.head? == some (Tok.id target)) with
--   | [_, _, Tok.at, Tok.coord x y] => (x, y)
--   | [_, _, Tok.coord dx dy, Tok.from, Tok.id frm] => Prod.map (· + dx) (· + dy) <$> find frm ins
--   | [_, _, Tok.between, Tok.id a, _, Tok.id b] => (fun (x1, y1) (x2, y2) => ((x1 + x2) / 2, (y1 + y2) / 2)) <$> find a ins <*> find b ins
--   | _ => none

-- partial def find (target : String) (ins : List (List Tok)) : List (Int×Int) :=
--   let ts := ins.filter (·.head? == some (Tok.id target))
--   ts.flatMap (match · with
--   | [_, _, Tok.at, Tok.coord x y] => [(x, y)]
--   | [_, _, Tok.coord dx dy, Tok.from, Tok.id frm] => (find frm ins).map (fun (x, y) => (x + dx, y + dy))
--   -- | [_, _, Tok.between, Tok.id a, _, Tok.id b] => (fun (x1, y1) (x2, y2) => ((x1 + x2) / 2, (y1 + y2) / 2)) <$> find a ins <*> find b ins
--   | [_, _, Tok.between, Tok.id a, _, Tok.id b] => (find a ins).flatMap (fun (x1, y1) => (find b ins).map (fun (x2, y2) => ((x1 + x2) / 2, (y1 + y2) / 2)))
--   | _ => []
--   )
  -- match ins.find? (·.head? == some (Tok.id target)) with
  -- | [_, _, Tok.at, Tok.coord x y] => (x, y)
  -- | [_, _, Tok.coord dx dy, Tok.from, Tok.id frm] => Prod.map (· + dx) (· + dy) <$> find frm ins
  -- | [_, _, Tok.between, Tok.id a, _, Tok.id b] => (fun (x1, y1) (x2, y2) => ((x1 + x2) / 2, (y1 + y2) / 2)) <$> find a ins <*> find b ins
  -- | _ => none

-- partial def bfs (q : List String) (ins : List (List Tok)) (seen : List (String×(Int×Int))) : List (Int×Int) :=
--   match seen.find? (·.1 == q.head!) with
--   | some (_, x, y) => if q.length === 1 [(x, y)]
--   | _ => []

abbrev Row := List (String×Rat) × Rat × Rat

def coef (r : Row) (k : String) : Rat :=
  r.1.find? (·.1 == k) |>.map (·.2) |>.getD 0

def sub (r p : Row) (f : Rat) : Row :=
  if f == 0 then r
  else ((r.1 ++ p.1).map (·.1) |>.eraseDups |>.map (fun k => (k, coef r k - f * coef p k)) |>.filter (·.2 != 0),
    r.2.1 - f * p.2.1, r.2.2 - f * p.2.2)

def toRow : List Tok → Option Row
  | [.id a, _, .at, .coord x y] => some ([(a, 1)], x, y)
  | [.id a, _, .coord dx dy, .from, .id b] => some ([(a, 1), (b, -1)], dx, dy)
  | [.id z, _, .between, .id a, _, .id b] => some ([(z, 2), (a, -1), (b, -1)], 0, 0)
  | _ => none

def insertRow (piv : List (String×Row)) (r : Row) : List (String×Row) :=
  let r := piv.foldl (fun r (k, p) => sub r p (coef r k)) r
  match r.1.head? with
  | none => piv
  | some (v, c) =>
    let r := (r.1.map (fun (k, x) => (k, x / c)), r.2.1 / c, r.2.2 / c)
    (v, r) :: piv.map (fun (k, p) => (k, sub p r (coef p v)))

def locate (name : String) (ins : List (List Tok)) :=
  match ins.filterMap toRow |>.foldl insertRow [] |>.find? (·.1 == name) with
  | some (_, [_], x, y) => s!"{x},{y}"
  | _ => "unknown"

def part1 (input : List (List Tok)) :=
  locate "SHOVEL" input

def part2 (input : List (List Tok)) :=
  locate "X" input

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 (parse input)}"
  IO.println s!"Part 2: {part2 (parse input)}"
