namespace String

def nonEmptyLines (s : String) : List String :=
  (s.splitOn "\n").map (·.trimAscii.copy) |>.filter (· ≠ "")

def toNats (s : String) : List Nat :=
  s.nonEmptyLines.map toNat!

end String
