import Std.Data.HashMap
import AoC.Util

namespace Day01

def frequencies (l: List Nat): Std.HashMap Nat Nat :=
 let rec aux (l1: List Nat) (m: Std.HashMap Nat Nat): Std.HashMap Nat Nat :=
   match l1 with
   | [] => m
   | x::ys =>
     let m' := if (m.contains x) then m.insert x (m[x]! + 1) else m.insert x 1
     aux ys m'
  aux l {}

def multiplyTopThreeBy (m: Std.HashMap Nat Nat) (f: (Nat × Nat) -> (Nat × Nat) -> Bool): Nat :=
  m.toList
   |>.mergeSort f
   |>.take 3
   |>.map (fun a => a.1)
   |>.foldl Nat.mul 1

def multiplyTopThree (m : Std.HashMap Nat Nat) : Nat :=
  multiplyTopThreeBy m (fun a b => a.2 >= b.2)

def multiplyLastThree (m: Std.HashMap Nat Nat): Nat :=
  multiplyTopThreeBy m (fun a b => a.2 <= b.2)

def part1 (input : String) : Nat :=
  multiplyTopThree (frequencies input.toNats)

def part2 (input : String) : Nat :=
  multiplyLastThree (frequencies input.toNats)

end Day01

def main : IO Unit := do
  let input ← IO.FS.readFile "inputs/day01.txt"
  IO.println (Day01.part1 input)
  IO.println (Day01.part2 input)
