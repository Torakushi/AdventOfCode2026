import Std.Data.HashMap

namespace String

def nonEmptyLines (s : String) : List String :=
  (s.splitOn "\n").map (·.trimAscii.copy) |>.filter (· ≠ "")

def toNats! (s : String) : List Nat :=
  s.nonEmptyLines.map toNat!

end String

def List.frequencies [BEq α] [Hashable α] (l : List α) : Std.HashMap α Nat :=
  l.foldl (fun m x => m.insert x (m.getD x 0 + 1)) {}
