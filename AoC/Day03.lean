import Std.Data.HashSet
import AoC.Util

namespace Day03

def treePositions (input : String) : Array (Int × Int) :=
  (input.nonEmptyLines.map (·.toList.toArray)).toArray.zipIdx.flatMap fun (row, i) =>
    row.zipIdx.filterMap fun (c, j) =>
      if c == '#' then some ((i : Int), (j : Int)) else none

def before (p q : Int × Int) : Bool :=
  p.1 < q.1 || (p.1 == q.1 && p.2 < q.2)

def closesSquareFrom (isTree : Int × Int -> Bool) (p q : Int × Int) : Bool :=
  let dy := q.1 - p.1
  let dx := q.2 - p.2
  let r := (p.1 + dx, p.2 - dy)
  let s := (q.1 + dx, q.2 - dy)
  isTree r && isTree s && before p r && before p s

def closesAlignedSquare (isTree : Int × Int -> Bool) (p q : Int × Int) : Bool :=
  p.1 == q.1 && closesSquareFrom isTree p q

def countSquares (trees : Array (Int × Int)) (test : Int × Int -> Int × Int -> Bool) : Nat :=
  -- without for loop to stay full FP
  trees.zipIdx.foldl (fun acc (p, i) =>
    trees.foldl (fun acc' q => if test p q then acc' + 1 else acc') acc (start := i + 1))
    0

def part1 (input : String) : Nat :=
  let trees := treePositions input
  let set := Std.HashSet.ofList trees.toList
  let isTree := (set.contains ·)
  -- to refactor later to be more readabile
  let test := fun p q => closesAlignedSquare isTree p q
  countSquares trees test

def part2 (input : String) : Nat :=
  let trees := treePositions input
  let set := Std.HashSet.ofList trees.toList
  let isTree := (set.contains ·)
  let test := fun p q => closesSquareFrom isTree p q
  countSquares trees test

end Day03

def main : IO Unit := do
  let input ← IO.FS.readFile "inputs/day03.txt"
  IO.println (Day03.part1 input)
  IO.println (Day03.part2 input)
