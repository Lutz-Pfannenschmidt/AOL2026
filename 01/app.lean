import Std

def readNats (path : System.FilePath) : IO (Array Nat) := do
  let contents ← IO.FS.readFile path
  return contents.splitOn "\n"
    |>.map (·.trimAscii)
    |>.filter (!·.isEmpty)
    |>.map (·.toNat!)
    |>.toArray

def occurrenceCounts (xs : Array Nat) : Std.HashMap Nat Nat :=
  xs.foldl (init := {}) fun counts n =>
    counts.insert n (counts.getD n 0 + 1)

def day1 (nums : Array Nat) : Nat × Nat :=
  let m := occurrenceCounts nums
  let so := nums.toList.eraseDups |>.toArray |>.mergeSort (fun a b => (m.get! a) > (m.get! b))
  let le := so.size
  (so[0]!*so[1]!*so[2]!,  so[le-1]!*so[le-2]!*so[le-3]!)


def main : IO Unit := do
  let nats <- readNats "01/input.txt"
  let res := day1 nats
  IO.println res.1
  IO.println res.2

def testInput : Array Nat := #[57,57,55,57,76,78,57,45,43,78,43,76,43,78,57,45,57,76,43,43,76]
example : day1 testInput = (186276, 193050) := by native_decide
