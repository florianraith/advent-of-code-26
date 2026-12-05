inductive Lex where
  | num (n : Nat)
  | brak
  | mul
  | div
  | arr
  | oct
  | bksp
  deriving Repr, BEq

inductive Tok where
  | num (n : Nat)
  | mul (n : Nat)
  | div (n : Nat)
  | repl (n m : Nat)
  | oct
  | bksp
  deriving Repr, BEq

partial def lex (input : List Char) : Option (List Lex) :=
  match input with
  | [] => some []
  | '[' :: r | ']' :: r => (Lex.brak :: ·) <$> lex r
  | '*' :: r => (Lex.mul :: ·) <$> lex r
  | '/' :: r => (Lex.div :: ·) <$> lex r
  | '-' :: '>' :: r => (Lex.arr :: ·) <$> lex r
  | 'o' :: 'c' :: 't' :: r => (Lex.oct :: ·) <$> lex r
  | 'b' :: 'k' :: 's' :: 'p' :: r => (Lex.bksp :: ·) <$> lex r
  | xs => match xs.span Char.isDigit with
          | ([], _) => none
          | (nums, r) => (Lex.num (String.ofList nums |>.toNat!) :: ·) <$> lex r

def tok (input : List Lex) : Option Tok :=
  match input.tail.dropLast with
  | [.num n, .arr, .num m] => Tok.repl n m
  | [.num n] => Tok.num n
  | [.mul, .num n] => Tok.mul n
  | [.div, .num n] => Tok.div n
  | [.oct] => Tok.oct
  | [.bksp] => Tok.bksp
  | _ => none

def parse (input: String) : List Tok :=
  input.trimAscii.toString |>.splitOn " " |>.mapM (·.toList |> lex >=> tok) |>.get!

def apply (bounded : Bool) (acc : Nat) : Tok → Nat
  | .num n => clip <| acc * 10 + n
  | .mul n => clip <| acc * n
  | .div n => clip <| acc / n
  | .repl n m => clip <| (toString acc).replace (toString n) (toString m) |>.toNat!
  | .oct => clip <| Nat.toDigits 8 acc |> String.ofList |> String.toNat!
  | .bksp => clip <| acc / 10
  where clip x := if x >= 10000 && bounded then acc else x

def cartesian (xs : List α) (ys : List (List α)) : List (List α) :=
  xs.flatMap (fun a => ys.map (fun b => (a :: b)))

def part1 (buttons : List Tok) : Nat :=
  buttons.map ([·])
  ++ cartesian buttons (buttons.map ([·]))
  ++ cartesian buttons (cartesian buttons (buttons.map ([·]))) -- there is probably a better way to get all button combinations but i am lazy
  |>.map (·.foldl (apply false) 0)
  |>.eraseDups
  |>.sum

partial def build (acc : List Nat) (todo : List Nat) (buttons : List Tok) : List Nat :=
  let newAcc := (acc ++ todo).eraseDups
  if newAcc.length == acc.length then acc
  else build newAcc (todo.eraseDups.removeAll acc |>.flatMap (fun i => buttons.map (apply true i ·))) buttons

def part2 (buttons : List Tok) : Nat :=
  build [] [0] buttons |>.sum

def main : IO Unit := do
  let input ← (← IO.getStdin).readToEnd
  IO.println s!"Part 1: {part1 (parse input)}"
  IO.println s!"Part 2: {part2 (parse input)}"
