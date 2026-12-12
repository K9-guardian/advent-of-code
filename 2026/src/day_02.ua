Input ← ↘¯1 &fras "input/d2.txt"

PartOne ← (
  ⊂ "r"           # add starting position
  ⊗ "roygbv"      # convert to Z mod 6
  ⧈₂(+₁ ◿₆ -₁ /-) # get distances traveled
  /+              # get total distance
)

PartOne Input
## 3228

Input
⊏⍖ ⊸⊗ "oygbvr" # order by furthest distance traveled
PartOne
## 5443
