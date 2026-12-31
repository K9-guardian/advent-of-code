# Experimental!
Input ← ⊜∘ ⊸≠@\n &fras "input/d9.txt"

# Input ← [
#   "...#.."
#   "......"
#   "F...F."
#   "L..7.."
#   "......"
#   "...#.."
# ]

# Input ← [
#   ".........."
#   ".|.F..|..."
#   "..|....-.."
#   "...L.F-..J"
#   "L...#...-."
#   ".....-...|"
#   "..7#L..|.."
#   "|........."
#   "..||..-.-."
#   ".........."
# ]

# Input ← [
#   "F7F-7F7F-7"
#   "|||FJ||L7|"
#   "||||FJL-J|"
#   "|LJLJF---J"
#   "L--7#L---7"
#   "F--JF-7F7|"
#   "|F7#L7||||"
#   "|||F7|LJLJ"
#   "|||||L---7"
#   "LJLJL----J"
# ]

# match the order of A₂
West  ← [1 0 0 0]
North ← [0 1 0 0]
East  ← [0 0 1 0]
South ← [0 0 0 1]

Chars  ← "#.|-F7LJ"
Traces ← "|-F7LJ"
Dirs ← [
  [0 0 0 0]
  [NaN NaN NaN NaN]
  ↥ North South
  ↥ East West
  ↥ East South
  ↥ South West
  ↥ North East
  ↥ North West
]
Micros ← [0 0 2 3 5 7 11 13]

CharToDir    ← ˜get (map Chars Dirs)
DirToChar    ← ˜get (map Dirs Chars)
CharToMicros ← ˜get (map Chars Micros)

Nodes ← °△△Input

# We need to iteratively "fill" in the traces.
# Each trace is guaranteed to only have 2 connections.
# We need to logically deduce what the trace could be given its neighbors.
# We have no information from "." traces - these can be anything.
# The "#" traces give us negative information, and the "FLJ7" traces give us both positive and negative information.
# So binary isn't enough here - we need to represent positive, negative, and unknown.
# Let's use 1 = open, 0 = blocked, NaN = unknown.
# We only have 6 possible traces, so it's reasonable to search for them?

# Traces ? Neighbors
Ground ← memo(
  ⊡ ↻₂≡˙⊟ ⇡4 CharToDir # get values for each side
  ˜▽Traces ≡⌟(/↧ ≡(↥ ⊃(=|↥ ∩(=NaN)))) CharToDir Traces
)

# Trace ? Neighbors
FillDmgTrace ← memo(⨬(@.|⊢) =₁⊸⧻ Ground)

# RemainingCoords Board FilledCoords ? UnfilledCoords Board₀
Deduce ← ⍥(
  ≠₀⊸⧻ # handle empty queue
  ⨬(∘
  | ⊙⟜(⍉ ⬚@#↻A₂) # UnfilledCoords Board₀ Neighbors FilledCoords ? _ Board₀
    ⟜⍜(
      ⟜∩⌞⊡
    | ≡(
        ⊙⊙⊸FillDmgTrace # Coord Trace₀ Trace Neighbors ? Coord Trace₀ Neighbors
      )
      ⍜˜▽(⋅[¯1 ¯1]) ⊙⊸= # Coords Traces _ ? Coords₀ Traces₀ Traces _
    )
    ⊙⊙⊙◌            # Coords₀ Coords Board ? Coords₀ Coords Board Neighbors
    ⤚≡≍             # Visited Coords₀ _ ? Coords₀ Coords _
    ⊃(⊙⊙∘|⊂ ▽ ⊙⊙⋅∘) # add to accumulator
    ▽¬              # remove visited nodes from queue
  )
) ∞ ⊙⊙[]

PosFactors ← ⊞+ ⊃(+₁|×₁₀₀₀) ⇡⧻Input

PrintTime ← /+♭ ×PosFactors ≡₁CharToMicros

DmgTraces ← ⊚⌕@. Input

# PrintTime ⋅⊙◌ Deduce DmgTraces Input

# check if every "." trace can be ground
# Groundable ? UnfilledCoords Board
Groundable ← (
  ⊡ ⊙(⍉ ⬚@#↻A₂)    # neighbors for all "." traces
  /↧ >₀ ≡(⧻Ground) # unsolvable if we cannot ground a trace
)

Obstrs ← ⧻⊚ =@# Input

# adj matrix is too slow here so using adj list
# this is still kinda slow but this doesn't run very often
# "." traces are treated as obstructions
BoardToGraph ← (
  ⊃(∘|˙⊞⊂ ⇡⧻) # Board Coords ?
  ∩₂(/⊂)      # iterate over coords
  ⬚¯1≡(
    ⊸≠@. # check if we have a damaged trace
    ⨬([]
    | ˜⊡Nodes ≡⌟+ ˜⊏↻₂A₂ ⊚ CharToDir # Edge ? Trace Coord
    )
  )
)

# we need both the coords and the graph here to get the directions
# assumes we are passing in non "." coords
# does not output edges connecting to "." traces
# Edges ? Coords Board
CoordsToEdges ← (
  ⊸(˜⊡Nodes) ⊃(∘|≡(˜⊏↻₂A₂ ⊚ CharToDir) ⊡|¤⋅∘) # Nodes Coords Dirs Board ?
  ⊙⍚(≡(˜⊡Nodes) ▽ ≠@. ⤚≡⌟(⊡) ≡⌞+)             # get successors
  ◴ ≡⍆ /◇⊂ ⍚(≡⊂)                              # make normalized edges
)

# check if board is connected
# Connected ? Board
Connected ← (
  # ⊸&p
  # i think 0 is guaranteed to be connected to 1, so we can always cut that
  ⍜(⊏0_1)(≡⍜⊢(⋅¯1)) BoardToGraph                # cut 0-1 edge
  ⊸(±⧻path(▽ ⊸≠¯1 ⊡|=₁) 0)                      # check if we have a path from 0 to 1
  ⨬(0|=(⧻♭Nodes) +Obstrs ⧻⊢path(▽ ⊸≠¯1 ⊡|=₁) 0) # check if path covers all nodes
)

# check if graph contains a cycle
# we don't need the graph for this since we already have the edges
# Parents Sizes Cyclic ? Edges Parents Sizes
Cyclic ← (
  ⊙⊙⊙0                            # Edges Parents Sizes Cyclic ?
  ∧(⊸≡⌟(⍥⊡∞)                      # get parents
    ⊃(⊙⊙∘|/= ⊙⋅⋅◌)                # update acyclic
    ⊃(⊏⍏ ⤚⊏ ⊙⋅∘|⋅⊙∘)              # sort nodes by size
    ⊃(⌝⊸⊏ °⊟|⍜⊡+ ⊙⊃(⋅∘|⊡) °⊟ ⊙⋅∘) # Parents Sizes ? Edge Parents Sizes
  | ¬⋅⋅⋅∘                         # fold while acyclic
  )
)

# pick a candidate "." trace to ground
# UnfilledCoords CandIdx CandVals ? UnfilledCoords₀ Board
Cand ← (
  ⤚⊡ ⊙(⍉ ⬚@#↻A₂)  # Neighbors UnfilledCoords ?
  ⊢⍏ ⊸≡◇⧻ ⍚Ground # get cand with min grounds
  ⊃(⋅↘₁|⋅⊢|°□⊢) ∩⌞↻
)

# state is a {Edges Parents Sizes UnfilledCoords Board}
# we get edges from the initial Deduce
# if our state is unsolvable, whole state gets dropped

Parents₀ ← ♭Nodes
Sizes₀   ← ≡⋅1 Parents₀

State₀ ← (
  Deduce DmgTraces Input # UnfilledCoords Board FilledCoords ?
  ⊃{CoordsToEdges⋅⊃(⋅∘|∘)|Parents₀|Sizes₀|⊙∘}
)

# Parents Sizes Solveable ? Edges Parents Sizes UnfilledCoords Board
Solveable ← (
  >₀⧻ ◡⋅⋅⋅∘ # unsolvable if we're out of unfilled coordinates
  ⨬(⊙⊙⋅⋅⋅0
  | Cyclic # Parents Sizes Cyclic ? Edges Parents Sizes
    ⊙⊙(    # keep Parents and Sizes on stack
      # ?₃
      ⨬(Groundable|⋅⋅0) # Solveable ? Cyclic UnfilledCoords Board
    )
  )
)

# check if state is solved
# Solved ? State
Solved ← (
  °□⊡₄           # Board ?
  ⊸(/↥ =@. ♭)    # check if we have "." traces
  ⨬(Connected|0) # check if board is connected
)

# given a state, returns a list of new states to traverse
# empty if state is unsolvable
# States ? State
DFS ← (
  ∩₅°□°⊟₅                      # Edges Parents Sizes UnfilledCoords Board ?
  ⊃(⊃(⋅⋅∘|⊙∘) Solveable|⋅⋅⋅⊙∘) # Solveable Parents Sizes UnfilledCoords Board ?
  ⨬(⋅⋅⋅⋅{}
  | ⊙⊙(
      # TODO: Add CandIdx to the FilledCoords
      ⊸Cand           # UnfilledCoords CandIdx CandVals Board ? UnfilledCoords₀ Board
      ⊙⤚(≡(⌝⊸⊡) ¤⊙⊙¤) # _ Boards CandIdx ? _ CandIdx CandVals Board
      ⊙⊙⍚⌟⊂ ⍚⌞Deduce  # UnfilledCoords Boards FilledCoords ? UnfilledCoords Boards₀ CandIdx
    )
    # ? Parents Sizes UnfilledCoords Boards FilledCoords
    ⍚⌞₂⊃{CoordsToEdges⋅⋅⋅⊃(⋅∘|∘)|∘|⋅∘|⋅⋅∘|⋅⋅⋅∘} # create new states
  )
)

# &p◌Deduce DmgTraces Input

# Connected Input

# ⍜now(PrintTime °□⊡₄ °□⊢ ⍢(⊂ DFS °□°⊂|¬Solved °□⊢) {State₀})

# I think the core issue is DFS doesn't work.
# It might be possible to extend the deduction algorithm lookahead instead?
# I'm looking at this specific situation in my input.
# |F..
# J..7
# -..J
# --7F
# This kind of pattern seems to show up a lot.
# It's obvious that we can't have L to the left of J, since that will force a cycle with F to 7.
# Thus, we can deduce we must have - to the left of J.
# I'm wondering if we can come up with enough of these lookaheads to avoid any backtracking.
