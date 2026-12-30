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

# We need to iteratively "fill" in the traces.
# Each trace is guaranteed to only have 2 connections.
# We need to logically deduce what the trace could be given its neighbors.
# We have no information from "." traces - these can be anything.
# The "#" traces give us negative information, and the "FLJ7" traces give us both positive and negative information.
# So binary isn't enough here - we need to represent positive, negative, and unknown.
# Let's use 1 = open, 0 = blocked, NaN = unknown.
# We only have 6 possible traces, so reasonable to search for them?

# Traces ? Neighbors
Ground ← memo(
  ⊡ ↻₂≡˙⊟ ⇡4 CharToDir # get values for each side
  ˜▽Traces ≡⌟(/↧ ≡(↥ ⊃(=|↥ ∩(=NaN)))) CharToDir Traces
)

# Trace ? Neighbors
FillDmgTrace ← memo(⨬(@.|⊢) =₁⊸⧻ Ground)

Deduce ← ⍥(
  ⊃(⊚⌕@.|∘|⍉ ⬚@#↻A₂) # DmgTraceIdxs Board Neighbors ?
  ⊸(≍°△0_2)          # handle solved input
  ⨬(⍜(∩⌞⊡|≡(⋅FillDmgTrace))|⋅∘)
) ∞

PosFactors ← ⊞+ ⊃(+₁|×₁₀₀₀) ⇡⧻Input

PrintTime ← /+♭ ×PosFactors ≡₁CharToMicros

PrintTime Deduce Input

# For part 2, it looks like we need to backtrack.
# We want to guess a trace and then continue deducing.
# I might be able to use path for this?

# check if each "." trace can be ground
Groundable ← (
  ˜⊡ ⊃(⍉ ⬚@#↻A₂|⊚⌕@.) # neighbors for all "." traces
  /↧ >₀ ≡(⧻Ground)    # unsolvable if we cannot ground a trace
)

# We want to prune boards early if we have created a cycle and not all "." traces are filled.
# One way to think about this is to check if all traces are reachable from each other.
# "." traces become a junction connecting as much as possible.

Nodes ← °△△Input

# Obstrs ← ¬ ⬚0↯ [⧻♭Nodes] °⊚ ˜⊡Nodes ⊚ =@# Input
Obstrs ← ⧻⊚ =@# Input

# adj matrix is too slow here so using adj list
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

# check if board is connected
Connected ← (
  # i think 0,0 is guaranteed to be connected to 1,0, so we can always cut that
  ⍜(⊏0_1)(≡⍜⊢(⋅¯1)) BoardToGraph                # cut 0,0 - 1,0
  ⊸(±⧻path(▽ ⊸≠¯1 ⊡|=₁) 0)                      # check if we have a path from 0,0 -> 1,0
  ⨬(0|=(⧻♭Nodes) +Obstrs ⧻⊢path(▽ ⊸≠¯1 ⊡|=₁) 0) # check if path covers all nodes
)

# check if board contains a cycle
Cyclic ← (
  ◴ /⊂ ≡≡⌞(⍆⊂) ∩⌞▽ ⊃(≡(¬≍[¯1 ¯1])|°⊏) BoardToGraph # get normalized edges
  ⊙(⟜(≡⋅1) ♭Nodes 0)                               # Edges Parents Sizes Cyclic ?
  ∧(⊸≡⌟(⍥⊡∞)                                       # get parents
    ⊃(⊙⊙∘|/= ⊙⋅⋅◌)                                 # update acyclic
    ⊃(⊏⍏ ⤚⊏ ⊙⋅∘|⋅⊙∘)                               # sort nodes by size
    ⊃(⌝⊸⊏ °⊟|⍜⊡+ ⊙⊃(⋅∘|⊡) °⊟ ⊙⋅∘)                  # Parents Sizes ? Edge Parents Sizes
  | ¬⋅⋅⋅∘                                          # fold while acyclic
  )
  ⋅⋅∘ # return if cyclic
)

Solveable ← ⨬(0|Groundable) ⊸(¬Cyclic)

# pick a candidate "." trace to ground
# CandIdx CandVals ? Board
Cand ← (
  ⊸˜⊡ ⊃(⍉ ⬚@#↻A₂|⊚⌕@.)          # neighbors and idxs for "." traces
  ⊃(⋅∘|°□∘) ∩⌞⊡ ⊢⍏ ⊸≡◇⧻ ⍚Ground # get cand with min grounds
)

⍢(⊂ ⨬(""|≡(Deduce ⌝⊸⊡) ¤⊙⊙¤ ⊸Cand) ⊸Solveable °⊂
| ⨬(1|¬Connected) ⊸(/↧ ≠@. ♭) ⊢
) [Deduce Input]
PrintTime ⊢
