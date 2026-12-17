Input ← ⊜□⊸≠@\n &fras "input/d7.txt"

# Input ← {
#   "A is at 10606,13707"
#   "B is +17,-161 from A"
#   "C is -91,+60 from D"
#   "E is at 10379,13888"
#   "G is +0,-0 from H"
#   "SHOVEL is between F and C"
#   "F is at 9960,13817"
#   "D is between E and B"
# }

# I'm thinking we want a couple data structures.
# Let's first start with a basic edge list for a topsort.
# We also want a way to store the instructions.
#  probably a map of node -> instruction
#  {"at" Coord}
#  {"from" X Distance}
#  {"between" X Y}
# Data definition?

┌─╴Instr
  |At {XY}
  |From {XY Node}
  |Between {NodeA NodeB}
└─╴

ParseInstr ← ⍣(
  ⊙(Instr.At ⊟∩⋕) °$"_ is at _,_"
| ⊙(Instr.From ⊟∩⋕) °$"_ is _,_ from _"
| ⊙Instr.Between °$"_ is between _ and _"
)

# Can't use a map here since we have duplicate keys
Instrs ← ≡⊟ ⍚ParseInstr Input

# Instrs ? Node
GetInstrs ← ▽ ?₂ ⤚≡⌟(≍ °□ ⊢) Instrs

# ⊢ GetInstrs "DKWRV"

# Nodes ? Instr
InstrToNodes ← ⍣(
  {} ◌ °Instr.At     # Nil ?
| ¤□ ◌ °Instr.From   # Node ?
| ⊟∩□ °Instr.Between # NodesAB ?
)

Nodes ← ◴ /◇⊂ ⍚(⊂ ⊙(InstrToNodes°□) °⊟) Instrs
Indices   ← ⇡₁ ⧻Nodes
NodeToIdx ← map Nodes Indices
IdxToNode ← map Indices Nodes

# Idx ? Instr
InstrToIndices ← /◇⊂ ⍚(˜get NodeToIdx) ?,1 InstrToNodes ?,1
# InstrToIndices unbox ?,1 get "TCVWGK" Instrs
⍚InstrToIndices ?,1 drop 0_1 GetInstrs "DKWRV"
# InstrToIndices unbox ?,1 get "TCVWGK" Instrs

# Edges ← /◇⊂ ⍚(
#   ⊓(˜get NodeToIdx ?₁|⍣(
#       ⋅0 °Instr.At ?₁                   # 0 ?
#     | ⋅(˜get NodeToIdx) °Instr.From     # Node ?
#     | ⊟∩(˜get NodeToIdx) °Instr.Between # Nodes ?
#     )
#   )
#   ?₂
#   # right sided rows due to ˜
#   ˜≡⌟⊂ # Edges ? Node Nodes
# ) °map Instrs

# get "VCFTMW" Instrs

# ▽ ≡/↥⊸=₅₆₄ Edges

# get 564_70_175_619 IdxToNode

# ˜get IdxToNode⊚ ⊢ °⊚ Edges

# # # Roots ← ≠"root" Edges

# # # Roots
