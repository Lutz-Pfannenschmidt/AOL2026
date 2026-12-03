import Std

def readF (p : System.FilePath) : IO (String) := do
  let s <- IO.FS.readFile p
  return s.trimAscii.toString

-- red (r), orange (o), yellow (y), green (g), blue (b), and violet (v).

-- def order := "roygbv"

def order : Std.HashMap Char Nat :=
  (∅ : Std.HashMap Char Nat)
    |>.insert 'r' 0
    |>.insert 'o' 1
    |>.insert 'y' 2
    |>.insert 'g' 3
    |>.insert 'b' 4
    |>.insert 'v' 5

def backwardRank (c : Char) : Nat :=
  match c with
  | 'r' => 0 | 'v' => 1 | 'b' => 2
  | 'g' => 3 | 'y' => 4 | 'o' => 5
  | _   => 6

def dist (pos step : Char) : Nat :=
  let a := order.get! pos
  let b := order.get! step
  let diff : Int := b - a
  if diff > 0 then diff.toNat else diff + 6 |>.toNat

example : dist 'r' 'r' = 6 := by native_decide
example : dist 'o' 'r' = 5 := by native_decide
example : dist 'o' 'y' = 1 := by native_decide

def p1 (prog: List Char) : Nat :=
  let (n, _) := prog.foldl (init := (0, 'r')) fun (acc: Nat × Char) curr =>
    -- dbg_trace "ac: {acc} c: {curr}"
    ((dist acc.2 curr) + acc.1, curr)
  n


def occurrenceCounts (xs : List Char) : Std.HashMap Char Nat :=
  xs.foldl (init := {}) fun counts n =>
    counts.insert n (counts.getD n 0 + 1)

def rearrange (prog : List Char) : List Char :=
  prog.mergeSort (fun a b => backwardRank a < backwardRank b)

def day2 (prog : List Char) : Nat × Nat :=

  -- let sum2 := prog.length * 6 - 5
  -- dbg_trace sum2

  (p1 prog, p1 (rearrange prog))


def main : IO Unit := do
  let programm <- readF "02/input.txt"
  let n := day2 programm.toList
  IO.println n


-- example : day2 "obbvb" = 16 := by native_decide
-- example : day2 "roygbv" = 11 := by native_decide
-- example : day2 "vbgyor" = 30 := by native_decide
-- example : day2 "vvvvvv" = 35 := by native_decide
