Input₀ ← &fras "input/d7.txt"

$ A is at 10606,13707
$ B is +17,-161 from A
$ C is -91,+60 from D
$ E is at 10379,13888
$ G is +0,-0 from H
$ SHOVEL is between F and C
$ F is at 9960,13817
$ D is between E and B
Input₀ ←

Input ← ⊜□⊸≠@\n Input₀

Nodes ← ⊂{"root"} ◴ /◇⊂ regex "[A-Z]+" Input₀
# Nodes     ← {"root" "A" "B" "C" "D" "E" "F" "G" "H" "SHOVEL"}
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

Instrs ← ∧(
  ⊃(Instr.Node)(Instr.Action) # Node Action ?
  ⊙⊃(⋅∘|⊙◌)                   # Node Map Action ? Node Action Map
  ⍜(°□ ⬚(□{})get)(⊂ ⊙□)       # insert Action
) Instrs₀ []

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

XYs ← ⍥(
  ⊚ ⊸≡(≍[NaN NaN]) # Nodes XYs ? XYs
  ⟜(˜get Instrs)   # Nodes Instrs _ ? Nodes _
  ∧◇Fold           # XYs ? Nodes Instrs XYs
) ∞ XYs₀

⊡ get "SHOVEL" NodeToIdx XYs
