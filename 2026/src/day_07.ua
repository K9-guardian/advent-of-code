Input₀ ← &fras "input/d7.txt"

Input ← ⊜□⊸≠@\n Input₀

Nodes     ← ⊂{"root"} ◴ /◇⊂ regex "[A-Z]+" Input₀
Indices   ← °△△ Nodes
NodeToIdx ← map Nodes Indices
IdxToNode ← map Indices Nodes

ParseExpression ← ⍣(
  °$"_ is at _" # A = XY -> A
  °⊚ (˜get NodeToIdx) ⊙◌
| °$"_ is _ from _" # A = B + XY -> A - B
  ⬚0+ ⊙¯ ∩(°⊚ ˜get NodeToIdx) ⊙◌
| °$"_ is between _ and _" # A = (B + C)/2 -> 2A - B - C
  ⬚0(++) ×2 ⊙∩¯ ∩₃(°⊚ ˜get NodeToIdx)
)

ParseResult ← ⍣(
  °$"_ is at _,_" # X,Y
  ◌ ⊙(⊟∩⋕)
| °$"_ is _,_ from _" # X,Y
  ◌ ⊙(⊟∩⋕) ⊙⊙⊙◌
| °$"_ is between _" # 0,0
  ◌ ⊙0_0 ⊙◌
)

A ← ⬚0≡ParseExpression Input
B ← ≡ParseResult Input

Matrix ← ≡⊂ A B

# Simplified Gauss-Jordan elimination.
# Search for a pivot in every row, and then fix the rest.
GaussJordanElim ← ⍥(
  (˜⊗ 1) ⊸>₀⌵ ⊸⊢ # find pivot col in first row
  ⤚(≠ ⊙⧻)        # check if pivot col is in range
  ⨬(◌
  | ⟜(˜⍜⊢˜÷ ⊸⊡ ⊂0) # scale first row by pivot amount
    ↘₁ ⊸˜≡⌟˜⊡      # get rest of pivot column
    - ⬚0⊂0 ⊞× ⊙⊸⊢  # get shift amounts and shift
  )
  ↻₁ # rotate for the next row
) ⊸⧻ # repeat for every row

RREF ← GaussJordanElim Matrix

↙¯2 ⊏ ⊢⊚ ⊸≡(⊡ (get "SHOVEL" NodeToIdx)) RREF
↙¯2 ⊏ ⊢⊚ ⊸≡(⊡ (get "X" NodeToIdx)) RREF
