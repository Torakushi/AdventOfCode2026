import Std.Data.HashMap
import AoC.Util

namespace Day02

inductive Color where
  | r
  | o
  | y
  | g
  | b
  | v
  deriving Repr, BEq, Hashable

def Color.toNat : Color -> Nat
  | .r => 0
  | .o => 1
  | .y => 2
  | .g => 3
  | .b => 4
  | .v => 5

def Color.ofChar? : Char -> Option Color
  | 'r' => some .r
  | 'o' => some .o
  | 'y' => some .y
  | 'g' => some .g
  | 'b' => some .b
  | 'v' => some .v
  | _   => none

def Color.distanceTo (a : Color) (c : Color) : Nat :=
  let aNat := a.toNat
  let cNat := c.toNat
  ((5 + cNat - aNat) % 6) + 1

def totalDistance (instructions : List Color) : Nat :=
  let rec aux : List Color -> (current : Color) -> (acc : Nat) -> Nat
    | [], _, acc' => acc'
    | x::ys, c, acc' =>
      let dist := c.distanceTo x
      aux ys x (acc' + dist)
  aux instructions Color.r 0

def part1 (input : String) : Nat :=
  totalDistance (input.toList.filterMap Color.ofChar?)

def part2 (input : String) : Nat :=
  let c := (input.toList.filterMap Color.ofChar?).frequencies
  let (_, total) := [Color.r, Color.v, Color.b, Color.g, Color.y, Color.o].foldl
    (fun (lastColor, total) n =>
      if c.contains n then
        (n, total + lastColor.distanceTo n + 6 * (c.getD n 0 - 1))
      else
        (lastColor, total))
    (Color.r, 0)
  total

end Day02

def main : IO Unit := do
  let input ← IO.FS.readFile "inputs/day02.txt"
  IO.println (Day02.part1 input)
  IO.println (Day02.part2 input)
