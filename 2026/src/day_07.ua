# Experimental!
# Input ← ⊜□⊸≠@\n &fras "input/d7.txt"

Input ← {
  "A is at 10606,13707"
  "B is +17,-161 from A"
  "C is -91,+60 from D"
  "E is at 10379,13888"
  "G is +0,-0 from H"
  "SHOVEL is between F and C"
  "F is at 9960,13817"
  "D is between E and B"
}

# I'm thinking we want a couple data structures.
# Let's first start with a basic edge list for a topsort.
# We also want a way to store the instructions.
#  probably a map of node -> instruction
#  {"at" Coord}
#  {"from" X Distance}
#  {"between" X Y}
# Data definition?

┌─╴Instr
  |At {Node XY}
  |From {Node XY From}
  |Between {Node NodeA NodeB}
└─╴

ParseInstr ← ⍣(
  Instr.At ⊙(⊟∩⋕) °$"_ is at _,_"
| Instr.From ⊙(⊟∩⋕) °$"_ is _,_ from _"
| Instr.Between °$"_ is between _ and _"
)

# Can't use a map here since we have duplicate keys
Instrs ← ⍚ParseInstr Input

# Nodes ? Instr
InstrToNodes ← ⍣(
  ¤□ ⊙◌ °Instr.At      # Node ?
| ⊟∩□ ⊙⋅∘ °Instr.From  # NodesAB ?
| ⊟₃∩₃□ °Instr.Between # NodesABC ?
)

Nodes     ← ◴ /◇⊂ ⍚InstrToNodes Instrs
Indices   ← ⇡₁ ⧻Nodes
NodeToIdx ← map Nodes Indices
IdxToNode ← map Indices Nodes

# Edges ? Instr
InstrToIndices ← /◇⊂ ⍚(˜get NodeToIdx) InstrToNodes
InstrToEdges ← ⍣(
  ¤⊂0 ◌◌ °Instr.At           # RootToNode ?
| ¤⇌ ◌◌◌ °Instr.From         # FromToNode ?
| ˜≡⌟⊂ °⊂ ◌◌◌ °Instr.Between # ListBetweenToNode ?
) ⟜InstrToIndices

Edges ← /◇⊂ ⍚InstrToEdges Instrs
Graph ← ⌝↘ /˜- ⊸△ °⊚Edges
Roots ← ⊚⊢Graph

# ? Graph Roots
TopSort ← ⍢(
  ?
  ⊙°⊂ # G N S ? G NS
  ?
  ◡˜(⊚⊡) # Ms G N ? G N
  ?
  ⊸₂∪≡⌟⊟ # Add N to each M
  ?
  ⊙⊙⊃(⋅∘|⊙◌) # Ms G S N ? Ms G N S
  ?
  ∧(|3.2
    ⟜⇌ # Ms MsR ? Ms
    # remove N->M edge from G
    ⊙⍜⊡(⋅0) # Ms G ? Ms MsR G0
    ?
    # check if we have incoming edges X->M
    >₀⧻ ? ⤚(⊚⊡) ? ⊙⊸⍉ ? ⊢ # Len(Is)B M G ? Ms G
    ?
    # Append M to S if Len(Is) == 0
    ⨬(⊃(⋅⊙◌|˜⊂ ⊙⋅∘)|⋅⊙∘) # G S ? Len(Is)B M G S
  )
  ?
| >₀ ⧻◌)

# ˜get IdxToNode TopSort Graph Roots
◡TopSort Graph Roots

# Graph Roots
# TopSort
# TopSort
# TopSort
# TopSort
# TopSort
# TopSort
# TopSort

# get [1 5 9 2 4 3 8] IdxToNode
# get "SHOVEL" NodeToIdx
