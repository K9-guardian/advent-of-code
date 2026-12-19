Input₀ ← &fras "input/d7.txt"

# $ A is at 10606,13707
# $ B is +17,-161 from A
# $ C is -91,+60 from D
# $ E is at 10379,13888
# $ G is +0,-0 from H
# $ SHOVEL is between F and C
# $ F is at 9960,13817
# $ D is between E and B
# Input₀ ←

Input ← ⊜□⊸≠@\n Input₀

Nodes     ← ⊂{"root"} ◴ /◇⊂ regex "[A-Z]+" Input₀
Indices   ← °△△ Nodes
NodeToIdx ← map Nodes Indices
IdxToNode ← map Indices Nodes

┌─╴Action
  |From {XY Node} # At can be thought of as From XY 0
  |Between {NodeA NodeB}
  |Beyond {NodeA NodeB} # NodeB + (NodeB - NodeA)
└─╴

~Instr {Node Action}

ParseInstr ← ⍣(
  °$"_ is at _,_" # Node X Y ?
  ¤ Instr (˜get NodeToIdx) ⊙(Action.From ⊙0 ⊟∩⋕)
| °$"_ is _,_ from _" # Node X Y NodeF ?
  ⊙(⊟∩⋕)              # _ XY _ ? _ X Y _
  ◡⊃(⋅⋅∘|¯⋅⊙◌|⊙⋅◌)    # NodeF -XY Node Node XY NodeF ?
  ⊟ ∩(Instr (˜get NodeToIdx) ⊙(Action.From ⊙(˜get NodeToIdx)))
| °$"_ is between _ and _"         # Node NodeA NodeB
  ◡(∩₆°□ °⊟₆ ⍜(⊏ 0_1)⇌ ˙⊂ ⇌⊟₃ ∩₃□) # NodeA NodeB Node NodeB NodeA Node Node NodeA NodeB ?
  ⊓(∩(Instr ⊙Action.Beyond ∩₃(˜get NodeToIdx))
  | Instr ⊙Action.Between ∩₃(˜get NodeToIdx)
  )
  ⊟₃
)

Instrs₀ ← /◇⊂ ⍚(ParseInstr) Input

# For part 2, we have to recognize that many of these nodes are "entangled".
# Let's say we have
# A is 5,10 away from B
# C is 5,10 away from B
# Without knowing B, we can deduce A and C must be at the same location!
# We also want to handle negatives here. For example
# A is 5,10 away from B
# B is -5,-10 away from C
# A and C once again must be at the same location!
# This also applies to between instructions. Consider
# A is between B and C
# D is between B and C
# Without knowing B and C, we can deduce that A and D must be at the same location!
# For between instructions, this behavior also applies to the endpoint nodes.
# Once we know 2 nodes are entangled, this can actually lead to discovering more entangled nodes!
# Consider
# A is 5,10 away from B
# C is -5,-10 away from D
# B is between E and F
# D is between E and F
# Here, B and D are entangled, which by consequence means A and C are entangled!
# Thus, finding entangled nodes will be a fixed point from these initial steps.
# Once we have discovered the entangled nodes, the simplest resolution is to clamp to one.

EntangledFrom ← (
  ▽ ⊸≡(⍣(1◌◌ °Action.From|0) Instr.Action) Instrs₀   # get from
  ≡(⊟₄ ⊙°⊟ ⊃(Instr.Node)(°Action.From Instr.Action)) # get nodes
  ⊂ ⊸≡(⍜(⊏ 1_2)¯ ⊏ 3_1_2_0)                          # append "reverse"
  ▽ ⊸≡(=₃/+↘₁/=) ⧅< 2                                # hopefully 2 is enough...
  ≡(/⊂ ≡⊢)
)

EntangledBetween ← (
  ▽ ⊸≡(⍣(1◌◌ °Action.Between|0) Instr.Action) Instrs₀ # get between
  ≡(⊟₃ ⊃(Instr.Node)(°Action.Between Instr.Action))   # get nodes
  ▽ ⊸≡(=₂/+/=) ⧅< 2                                   # hopefully 2 is enough...
  ≡(/⊂ ≡⌞▽ ⊸/≠)
)

Entangled ← ⊂ EntangledFrom EntangledBetween

Instrs₁ ← ∧(
  ⊃(Instr.Node)(Instr.Action) # Node Action ?
  ⊙⊃(⋅∘|⊙◌)                   # Node Map Action ? Node Action Map
  ⍜(°□ ⬚(□{})get)(⊂ ⊙□)       # insert Action
) Instrs₀ []

# idk how best to avoid duplicating here
Instrs ← (
  Instrs₁
  ∧(
    ⊙⊃(⋅∘|⊙◌) # Node Map Instrs ? Node Instrs Map
    ⍜(°□ get)(◴ ⊂ ⊙°□)
  ) ≡⊢Entangled ⊸get ≡⊣Entangled
  ∧(
    ⊙⊃(⋅∘|⊙◌) # Node Map Instrs ? Node Instrs Map
    ⍜(°□ get)(◴ ⊂ ⊙°□)
  ) ≡⊣Entangled ⊸get ≡⊢Entangled
)

XYs₀ ← °⊸⊢ 0_0 ≡(⋅[NaN NaN]) Indices

# XY ? Action XYs
ActionToXY ← (
  ⍣(°Action.From    # XY Node ?
    ⊙⊡              # _ XY ? _ Node XYs
    +               # XY ? XY0 XY1
  | °Action.Between # NodeA NodeB ?
    ∩⌟⊡             # XYa XYb ? NodeA NodeB XYs
    ÷2 +            # average
  | °Action.Beyond  # NodeA NodeB ?
    ∩⌟⊡             # XYa XYb ? NodeA NodeB XYs
    + ⊸-            # XYb+(XYb-XYa) ? XYa XYb
  )
)

# XYs ? Node Actions XYs
Fold ← (
  ⊙(⊸≡⌟◇ActionToXY) # _ XYs XYs ? _ Actions XYs
  ⊙/↧               # _ XY _ ? _ XYs _
  ⌝⊸⊡               # XYs ? Node XY XYs
)

XYs₁ ← ⍥(
  ⊚ ⊸≡(≍[NaN NaN]) # Nodes XYs ? XYs
  ⟜(˜get Instrs₁)  # Nodes Instrs _ ? Nodes _
  ∧◇Fold           # XYs ? Nodes Instrs XYs
) ∞ XYs₀

⊡ get {"SHOVEL"} NodeToIdx XYs₁
⊡ get {"SJDJS"} NodeToIdx XYs₁

XYs ← ⍥(
  ⊚ ⊸≡(≍[NaN NaN]) # Nodes XYs ? XYs
  ⟜(˜get Instrs)   # Nodes Instrs _ ? Nodes _
  # &p ⊸(˜get IdxToNode)
  ∧◇Fold # XYs ? Nodes Instrs XYs
) ∞ XYs₁

⊡ get {"RBRW"} NodeToIdx XYs

≡(&p) backget Instrs get {"TBPP" "MCCFB"} NodeToIdx
