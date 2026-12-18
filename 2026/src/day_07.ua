Input ← ⊜□⊸≠@\n &fras "input/d7.txt"

┌─╴Action
  |At {XY}
  |From {XY From}
  |Between {NodeA NodeB}
└─╴

~Instr {Node Action}

ParseInstr ← ⍣(
  Instr ⊙(Action.At ⊟∩⋕) °$"_ is at _,_"
| Instr ⊙(Action.From ⊟∩⋕) °$"_ is _,_ from _"
| Instr ⊙(Action.Between) °$"_ is between _ and _"
)

# Can't use a map here since we have duplicate keys
Instrs₀ ← ⍚ParseInstr Input

# I want to filter Instrs₀ to remove useless instructions.
# We only care about instructions for nodes we can access.
# From inspection, per node, there's only one instruction we need.

Reachable₀ ← ◴ ⍚Instr.Node Instrs₀

# Nodes ? Instr
ActionToNodes ← ⍣(
  {} ◌ °Action.At     # Node ?
| ¤□ ◌ °Action.From   # NodesAB ?
| ⊟∩□ °Action.Between # NodesABC ?
)

Instrs ← ⊙◌ ⍥(
  ▽ ⤚≡⌟◇(/× ˜∊ ActionToNodes Instr.Action)
  ⊙◴ ⟜⍚Instr.Node
) ∞ Instrs₀ Reachable₀

Nodes     ← ⍚Instr.Node Instrs
Indices   ← ⇡₁ ⧻Nodes
NodeToIdx ← map Nodes Indices
IdxToNode ← map Indices Nodes

NodeToInstr ← map ⍚⊃(Instr.Node)(Instr.Action) Instrs

# Edges ? Instr
InstrToEdges ← (
  ⊃(ActionToNodes Instr.Action)(Instr.Node)
  ⨬∘[0] ⊸≍[] ∩(˜get NodeToIdx)
  ≡⌟(⊂)
)

Edges ← /◇⊂ ⍚InstrToEdges Instrs
Graph ← °⊚Edges

InDeg ← /+ Graph

TopSort ← /◇⊂ ⍢(
  ⟜(⊚=₀)                # find n with indeg == 0
  ⊙⟜(/◇⊂ ⍚⊚ ˜⬚0⊏ Graph) # find all m with edges n->m
  ⬚0˜- ⊙(°⊚ ⤚⊂)         # dec indeg of all n and m
  ⊙□                    # box output for loop
| /↥=₀                  # loop while we have nodes to visit
)

XYs₀ ← ≡⋅[∞ ∞] °⊚ Indices

# XYs ? Action Node XYs₀
Fold ← ⍣(
  °Action.At
  ⊃(⋅∘|⊙◌) # Node XY ? XY Node
  ⌝⊸⊡
| °Action.From
  ⊃(⋅⋅∘|⊙⋅◌|⋅⊙◌)            # Node XY From ? XY From Node
  ⊙(+ ⊙⊸(⊡ ˜get NodeToIdx)) # Node XYf XYs ? Node XY From XYs
  ⌝⊸⊡
| °Action.Between
  ⊃(⋅⋅∘|⊙⋅◌|⋅⊙◌)                 # Node NodeA NodeB ? NodeA NodeB Node
  ⊙(÷₂ + ⊸∩⌟⊡ ∩(˜get NodeToIdx)) # Node aXYb XYs ? Node NodeA NodeB XYs
  ⌝⊸⊡
)

XYs₀
TopSort InDeg
↘₁ # remove root node
∧(Fold °□ ˜get NodeToInstr ⊸˜get IdxToNode)
⊡ (get "SHOVEL" NodeToIdx)
## [19621 15815]
