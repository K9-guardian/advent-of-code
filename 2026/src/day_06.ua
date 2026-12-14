Input ← ⊜□ ⊸≠@\n &fras "input/d6.txt"

# Input ← {
#   "7-8"
#   "6-9,8"
#   "1-4,6"
#   "5-7,6,2"
#   "9-2,4"
#   "3-1"
#   "8-3"
#   # "2-10"
#   # "10-2,17,11"
#   # "11-5,18,12"
#   # "12-7,19,16"
#   # "13-3,21,14"
#   # "14-8,22,15"
#   # "15-7,23,16"
#   # "16-12,24,20"
#   # "25-24,20"
# }

# ? InstrManualLine
Edges ← (
  ∩°□ °⊟ ⊜□ ⊸≠@- # StrA StrBs ?
  ⊓(⋕)(⊜⋕ ⊸≠@,)  # A Bs ?
  ⊂ ⊸≡⇌ ≡⌞⊂      # Edges ?
)

# Convert 2026 -> 1681 for adjacency matrix
Grid  ← °⊚ ⍜(♭)(⍜▽(⋅1681) ⊸(=₂₀₂₆)) /◇⊂ ⍚Edges Input
Nodes ← ◴♭⊚ Grid

# ? Grid
# clear edges with <4 connections
RemoveOuterEdges ← ×⊸⍉ ⍜▽↧₀ ⊸(<₄ ≡/+)

# ˜⊗4 ≡/+ ⍢(RemoveOuterEdges|>₂₈ /+♭) Grid
##

# Our input is a 41x41 grid of points.
# We're given the coordinates for 1,2,3, but this grid is shifted/flipped/rotated.
# From our grid structure, we can determine the corners, and subsequently the edges.
# We can repeat this to find concentric squares until our center.
# Let's say we start this process, and fix the four corners at 0,0 40,0 0,40 40,40.
# We should be able to determine coords for 1,2,3,2026 in this fixed representation.
# From there, we can figure out the 8 options for 1,2,3,2026 with flip/rot around 20,20.
# If we have found the correct flip/rotation, then 1,2,3 in our fixed representation should have the same distance to 1,2,3 in our real coordinates.
# This should uniquely give us our shift, and then we get 2026 by applying the shift!

Corners ← ▽⊸(≠0) ⊚ <₃ ≡/+ Grid
Corners
# ⊚ ⊡ 178 Grid

# Neighbors ← ⊚ ˜⊡Grid

# D₁ ← -₁ ⧻⊢path(Neighbors|=) 2026 1
# D₂ ← -₁ ⧻⊢path(Neighbors|=) 2026 2
# D₃ ← -₁ ⧻⊢path(Neighbors|=) 2026 3
