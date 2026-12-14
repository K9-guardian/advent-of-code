Input ← ↘¯1 &fras "input/d2.txt"

Part₁ ← (
  ⊂ "r"           # add starting position
  ⊗ "roygbv"      # convert to Z mod 6
  ⧈₂(+₁ ◿₆ -₁ /-) # get distances traveled
  /+              # get total distance
)

Part₁ Input
## 3228

Input
⊏⍖ ⊸⊗ "oygbvr" # order by furthest distance traveled
Part₁
## 5443
