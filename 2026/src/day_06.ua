Input ← ⊜□ ⊸≠@\n &fras "input/d6.txt"

# ? InstrManualLine
Edges ← (
  ∩°□ °⊟ ⊜□ ⊸≠@- # StrA StrBs ?
  ⊓(⋕)(⊜⋕ ⊸≠@,)  # A Bs ?
  ⊂ ⊸≡⇌ ≡⌞⊂      # Edges ?
)

# Convert 2026 -> 1681 for adjacency matrix
Graph ← °⊚ ⍜(♭)(⍜▽(⋅1681) ⊸(=₂₀₂₆)) /◇⊂ ⍚Edges Input
Nodes ← ◴♭⊚ Graph

# Graph ? Graph
# clear edges with <4 connections
RemoveOuterEdges ← ×⊸⍉ ⍜▽↧₀ ⊸(<₄ ≡/+)

Center ← ˜⊗4 ≡/+ ⍥₁₉RemoveOuterEdges Graph
Center
## 827

# Our input is a 41x41 grid of points.
# We're given the coordinates for 1,2,3, but this grid is shifted/flipped/rotated.
# From our grid structure, we can determine the corners, and subsequently the edges.
# We can repeat this to find concentric squares until our center.
# Let's say we start this process, and fix the four corners at 0,0 40,0 0,40 40,40.
# We should be able to determine coords for 1,2,3,2026 in this fixed representation.
# From there, we can figure out the 8 options for 1,2,3,2026 with flip/rot around 20,20.
# If we have found the correct orientation, then 1,2,3 in our representation should have
# the same distance to 1,2,3 in the real coordinates.
# This should uniquely give us our shift, and then we get 2026 by applying the shift!

Path ← ⊢path(⊚˜⊡ Graph|=)

Lattice₀ ← (
  ▽⊸(≠0) ⊚ <₃ ≡/+ Graph # Corners ?
  ▽=₄₁ ⊸≡(⧻Path °⊟) ⧅₂< # OuterEdges ?
  # tuples gives us a guaranteed ordering for edges
  ⬚0⌝⊡ [0_0 40_0 40_40 0_40] ◴ ⊂₃ ⊙◌ °⊟₄
)
Corners ← ≡⌟⊡ [0_0 40_0 40_40 0_40] Lattice₀

# ? Node Graph
Inset ← (
  ⊃(⊚⊡|⋅∘|⊙◌) # Neighbors Graph Node ?
  ⊢▽ ⤚≠ /(▽⊸∊) ≡⌟(⊚⊡)
)

Diagonals ← (
  ⍥₂₀(⤚⊃(≡⌟Inset|⋅RemoveOuterEdges)) Corners Graph
)

# CoordAToCoordB ? CoordA CoordB
Range ← ≡⌟+ ≡⌟× ⇡₀ ⊃(/↥⌵-|±-|∘)

# ? Index Corners Lattice
FillPerimeter ← (
  ⊏[0_0 1_0 1_1 0_1] ⊟ ⟜(+₄₀¯)      # create coords
  ∩(⧈₂∘ ˜⊂⊸⊢)                       # create cycle
  ∧(|3 ∧(|3 ⌝⊸⊡) ⊓(Range|Path) ∩°⊟) # fill lattice
)

Lattice ← ⌝⊸⊡ 20_20 Center ∧FillPerimeter ⇡20 Diagonals Lattice₀

Lights ← [47_30 29_59 56_35]

⊂ ⊸≡(≡⇌) ⍥₄(⊸(⇌⍉)) Lattice       # construct all flips/rotations
⊸≡(≡(⊢⊚) ⊃[=₁|=₂|=₃])            # find coords for 1,2,3
⊢ ∩⌞⊡ ⊸(⊢⊚≡(≍⊸↻₁)) ≡⌞(˜-) Lights # find correct shift
+ ⊙(⊢⊚=₁₆₈₁)                     # find coordinate for 2026
## "Maximum execution time exceeded"
