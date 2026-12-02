import Std.Data.HashMap
import AoC.Util

namespace Day01

def productOfTopThreeBy (le : Nat × Nat -> Nat × Nat -> Bool) (m : Std.HashMap Nat Nat) : Nat :=
  m.toList
   |>.mergeSort le
   |>.take 3
   |>.map (fun a => a.1)
   |>.foldl Nat.mul 1

def productOfMostFrequent (m : Std.HashMap Nat Nat) : Nat :=
  productOfTopThreeBy (fun a b => a.2 >= b.2) m

def productOfLeastFrequent (m : Std.HashMap Nat Nat) : Nat :=
  productOfTopThreeBy (fun a b => a.2 <= b.2) m

def part1 (input : String) : Nat :=
  productOfMostFrequent input.toNats!.frequencies

def part2 (input : String) : Nat :=
  productOfLeastFrequent input.toNats!.frequencies

end Day01

def main : IO Unit := do
  let input ← IO.FS.readFile "inputs/day01.txt"
  IO.println (Day01.part1 input)
  IO.println (Day01.part2 input)
