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

# Unfortunately will need to pad Between and Beyond but a small price to pay to avoid boxing. With this padding though it's straightforward to modify all nodes.
┌─╴Instr
  |From [Node From Pad X Y] # From=0,0 for At
  |Between [Node NodeA NodeB Pad Pad]
  |Beyond [Node NodeA NodeB Pad Pad] # Node = NodeB+(NodeB-NodeA)
└─╴

# Instr ?
ParseInstruction ← ⍣(
  °$"_ is at _,_"
  Instr.From (˜get NodeToIdx) ⊙(0 NaN ∩⋕)
| °$"_ is _,_ from _"
  ⊙⊙⊙⊙NaN
  ⊙⊙⊙(˜get NodeToIdx)
  ⊙∩⋕
  (˜get NodeToIdx)
  °⊟₅ ⊏ 0_3_4_1_2 ⊟₅
  Instr.From
| °$"_ is between _ and _"
  Instr.Between ∩₃(˜get NodeToIdx) ⊙⊙⊙∩NaN
)

Instrs₀ ← ≡◇ParseInstruction Input

# We want to add "reversed" From instructions.
# A is +5,+10 from B -> B is -5,-10 from A
Instrs₁ ← (
  ▽ ⊸(= (⊗ Instr.Variants □"From") ⊢⍉) Instrs₀ # filter From instrs
  ▽ ⊸(≠₀ ⊡₂⍉)                                  # remove At instrs (from = 0)
  ⍜⍉(⍜(⊏ 4_5)¯ ⊏ 0_2_1_3_4_5)                  # reversify
  ⊂ Instrs₀
)

# Now we need to search for "entangled" nodes.
# ? Instrs
EntangledFrom ← (
  ▽ ⊸(= (⊗ Instr.Variants □"From") ⊢⍉) # filter From instrs
  ▽ ⊸(≠₀ ⊡₂ ⍉)                         # remove At instrs (from = 0)
  ▽ ⊸≡(=₅/+/=) ⧅< 2                    # equiv pairs of instructions
  ≡(/⊂ ≡⌞▽ ⊸/≠)                        # get entangled nodes
)

# ? Instrs
EntangledBetween ← (
  ▽ ⊸(= (⊗ Instr.Variants □"Between") ⊢⍉) # filter Between instrs
  ▽ ⊸≡(=₅/+/=) ⧅< 2                       # equiv pairs of instructions
  ≡(/⊂ ≡⌞▽ ⊸/≠)                           # get entangled nodes
)

# A is 5,10 from B
# C is -5,-10 from D
# A is between B and D
# ? Instrs
EntangledFromBetween ← (
  ⊃(▽ ⊸(= (⊗ Instr.Variants □"From") ⊢⍉)    # filter From instrs
    ▽ ⊸(≠₀ ⊡₂ ⍉)                            # remove At instrs (from = 0)
  | ▽ ⊸(= (⊗ Instr.Variants □"Between") ⊢⍉) # filter Between instrs
  )
  ▽ ⊸≡(≍0_0/+ ⍜⍉(⊏ 4_5)) ⧅< 2 # filter for opposite indices
  ↯ ∞_3_6 ⊞⊂                    # join Froms with Betweens
  ?
  ▽ ⊸≡(=₂⧻◴ ⊡[0_2 1_2 2_2 2_3])
  ?
)
EntangledFromBetween Instrs₁
get [283 630 838 819] IdxToNode

# # These 2 functions should be enough to find a fixed point.
# Instrs₂ ← ⍥(
#   ⊂ ⊸⊃(
#     EntangledFrom
#   | EntangledBetween
#   ) # Entangled Instrs ? Instrs
#   ◴ ≡⍆ # normify
#   ∧(
#     # modify nodes
#     ˜⍜(♭ ⊏1_2_3 ⍉)(
#       ⊙°⊟       # _ E0 E1 ? _ Es
#       ⍜(˜▽)◌ ⟜= # replace E0 with E1
#     )
#   )
# ) ∞ Instrs₁

# # Now that we have a fixed point, we want to add Beyond instructions.
# Instrs₃ ← (
#   ▽ ⊸(= (⊗ Instr.Variants □"Between") ⊢⍉) Instrs₂ # between instrs
#   ≡(
#     Instr.Beyond °Instr.Between
#     ⊃(⊏ 0_2_3_1_4_5|⊏ 0_3_2_1_4_5)
#   ) # beyondify
#   ⊂₃ Instrs₂
# )

# # Before finding coordinates, we want to mapify Instrs.
# Instrs ← ⊕□ ⊸(⊡₁⍉) Instrs₂

# # Now we should be able to iteratively apply unstructions until we find SHOVEL and X.
# XYs₀ ← ⍜⊢⋅0_0 ≡⋅[NaN NaN] Indices

# # XYs ? Instr XYs
# FoldInstr ← (
#   ◡(≍[NaN NaN] ⊡ ⊡₁) # check if XY are already set
#   ⨬(◌
#   | ⊸(˜⊡ (
#         {"From" "Between" "Beyond"}
#         ⊗ Instr.Variants
#       ) ⊢
#     )               # get tag
#     ⨬(⊃(⊡₁|⊏4_5|⊡₂) # NodeA XY NodeB _ ? Instr _
#       ⊙⊙⊸⊡          # NodeA XY XYb XYs?
#       ⊙+            # NodeA XY XYs?
#     | ⊃(⊡₁|⊡₂|⊡₃)   # NodeA NodeB NodeC _? Instr _
#       ⊙⊸(∩⌟⊡)       # NodeA XYb XYc XYs ?
#       ⊙(÷₂ +)       # NodeA XY _ ?
#     | ⊃(⊡₁|⊡₂|⊡₃)   # NodeA NodeB NodeC _? Instr _
#       ⊙⊸(∩⌟⊡)       # NodeA XYb XYc XYs ?
#       ⊙(+ ⊸-)       # NodeA XY _ ?
#     )
#     ⌝⊸⊏
#   )
# )

# XYs ← ⍥(
#   ⊚ ⊸≡(≍[NaN NaN])    # nodes we haven't discovered
#   /◇⊂/◇⊂ ⍚(˜⊡ Instrs) # get instrs
#   ∧FoldInstr          # Apply to XYs
# ) ∞ XYs₀

# ⊏ (get {"SHOVEL"} NodeToIdx) XYs
# # XYs
