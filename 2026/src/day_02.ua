Input ← ↘¯1 &fras "input/d2.txt"

PartOne ← |1 (
  ⊂ "r"            # add starting position
  ⊗ "roygbv"       # convert to Z mod 6
  ⧈(+1 ◿6 -1 /-) 2 # get individual distances traveled
  /+               # get total distance
)

PartOne Input
## 3228

Input
⊏⍖ ⊸⊗ "oygbvr" # order by furthest distance traveled
PartOne
## 5443
