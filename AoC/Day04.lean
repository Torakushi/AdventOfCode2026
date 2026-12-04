import Std.Data.HashSet
import AoC.Util

namespace Day04

def matchPattern (s : String) (n : Nat) : Bool :=
  let rec aux (s : List Char) (p : Array Char) (i : Nat) : Bool :=
    match s with
    | [] => true
    | x :: ys =>
      let next := (i + 1) % p.size
      if x == '?' || x == p[i]! then aux ys p next
      else if p[i]! == '?' then aux ys (p.set! i x) next
      else false
  let chars := s.toList
  n > 0 && aux (chars.drop n) (chars.take n).toArray 0

def minimalPattern (s : String) : Nat :=
  let lengths := List.range' 1 s.length
  (lengths.find? (fun a => matchPattern s a)).getD s.length

def part1 (input : String) : Nat :=
  input.nonEmptyLines.map minimalPattern
  |>.foldl (· + ·) 0

def part2 (input : String) : Nat :=
  minimalPattern (String.join input.nonEmptyLines)

end Day04

def main : IO Unit := do
  let input ← IO.FS.readFile "inputs/day04.txt"
  IO.println (Day04.part1 input)
  IO.println (Day04.part2 input)
