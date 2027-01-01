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

Nodes       ← °△△Input
CoordToNode ← ˜⊡Nodes

# We need to iteratively "fill" in the traces.
# Each trace is guaranteed to only have 2 connections.
# We need to logically deduce what the trace could be given its neighbors.
# We have no information from "." traces - these can be anything.
# The "#" traces give us negative information, and the "FLJ7" traces give us both positive and negative information.
# So binary isn't enough here - we need to represent positive, negative, and unknown.
# Let's use 1 = open, 0 = blocked, NaN = unknown.
# We only have 6 possible traces, so it's reasonable to search for them?

# ? AdjTraces
Ground ← memo(
  ⊡ ↻₂≡˙⊟ ⇡4 CharToDir # get values for each side
  ˜▽Traces ≡⌟(/↧ ≡(↥ ⊃(=|↥ ∩(=NaN)))) CharToDir Traces
)

# ? AdjTraces
FillDmgTrace ← memo(⨬(@.|⊢) =₁⊸⧻ Ground)

# ? Board
DmgTraceCoords ← ⊚⌕@.

# NxNx4 matrix of [east south west north] adjacent traces of every trace
# ? Board
AdjTraces ← ⍉ ⬚@#↻A₂

# Board ? Board₀
Deduce ← ⍥(
  ⊃(DmgTraceCoords|∘|AdjTraces) # DmgTraceCoords Board AdjTraces ?
  ⊸(=₀⧻)                        # handle solved input
  ⨬(⍜(∩⌞⊡|≡(⋅FillDmgTrace))|⋅∘)
) ∞

PosFactors ← ⊞+ ⊃(+₁|×₁₀₀₀) ⇡⧻Input
PrintTime  ← /+♭ ×PosFactors ≡₁CharToMicros

PrintTime Deduce Input

# ? Board Board₀
FilledCoords ← ⊚≠

# ? Coord Board
CoordToDirs ← ˜⊏↻₂A₂ ⊚ CharToDir ⊡

# ? Coord Board
CoordToNeighbors ← (
  ◡CoordToDirs # Dir Coord Board ?
  ≡⌟+          # Neighbors _ ?
  ▽ ⊸≡(/↥>₀)   # filter coords with negative idxs (for Connected)
  ▽ ≠@. ⤚≡⌟⊡   # filter "." neighbors
)

# ? Coord Board
CoordToEdges ← (
  ⟜CoordToNeighbors # Coord Neighbors ?
  ≡⌞⊂ ∩CoordToNode  # make edges
)

# check if every "." trace can be ground
# Groundable ? Board
Groundable ← (
  ⊡ ⊃(DmgTraceCoords|AdjTraces) # neighbors for all "." traces
  /↧ >₀ ≡(⧻Ground)              # unsolvable if we cannot ground a trace
)

# coords of obstructions
Obstrs ← ⊚ =@# Input

# check if board is connected
# ? Board
Connected ← (
  # general idea is to cut an edge AB and check all nodes are visited in a path A->B
  # i think [0 0] is guaranteed to be connected to [0 1] so we can always cut that
  # we know [0 0] is "F", so [0 1] is either "7" or "-"
  # we want to transform [0 0] to "|," and [0 1] to either "|" or "L" respectively
  ⍜(⊡0_0)(⋅@|)                         # set [0 0] to "|"
  ⍜(⊡0_1)(⨬(⋅@L|⋅@|) ⊸=@7)             # set [0 1] to "7"->"|" or "-"->"L"
  ⊸(±⧻path(CoordToNeighbors|≍0_1) 0_0) # check if we have a path [0 0]->[0 1]
  ⨬(0
  | ⧻⊢path(CoordToNeighbors|≍0_1) 0_0 # get length of path
    =(⧻♭Nodes) +⧻Obstrs               # check path visits all nodes
  )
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
  ⊃(⋅⋅∘|⊙⊙◌) # Cyclic Parents Sizes ? Parents Sizes Cyclic
)

# pick a "." trace to ground
# CandCoord CandVals ? Board
Cand ← (
  ⤚⊡ ⊃(DmgTraceCoords|AdjTraces) # AdjTraces UnfilledCoords ?
  ⊢⍏ ⊸≡◇⧻ ⍚Ground                # get idx with min grounds
  ⊃(⋅∘|°□∘) ∩⌞⊡                  # get coord and possible values
)

# ? FilledCoords Board
PendingEdges ← ◴ ≡⍆ /◇⊂ ⍚⌟CoordToEdges

# state is a 4-tuple {Board PendingEdges Parents Sizes}
# PendingEdges are the edges we've added from candidate + deductions
# Board already has these edges, but Parents/Sizes have not been updated yet
~State {Parents Sizes Board PendingEdges}

# board with only "#" traces
Board₋₁ ← ⍜♭(⍜▽⋅@. ⊸≠@#) Input

Parents₀      ← ♭Nodes
Sizes₀        ← ≡⋅1 Parents₀
Board₀        ← Deduce Input
PendingEdges₀ ← PendingEdges ⤚FilledCoords Board₀ Board₋₁

State₀ ← State Parents₀ Sizes₀ (Deduce Input) PendingEdges₀

# Solveable Parents Sizes ? State
Solveable ← (
  ⊸⊃(State.PendingEdges|State.Parents|State.Sizes) # PendingEdges Parents Sizes State ?
  Cyclic                                           # Cyclic Parents Sizes _ ?
  ⨬(⊃(⋅⋅(Groundable State.Board)|⊙∘)               # Groundable Parents Sizes ? Parents Sizes State
  | 0⊙⊙◌                                           # 0 Parents Sizes ?
  )
)

# check if state is solved
# ? State
Solved ← (
  State.Board    # Board ?
  ⊸(/↥ =@. ♭)    # check if we have "." traces
  ⨬(Connected|0) # check if board is connected
)

# States ? State
DFS ← (
  ⊸Solveable # Solveable Parents Sizes State ?
  ⨬(⋅⋅⋅{}
  | ⊙⊙(
      State.Board                       # Board ?
      ⊸Cand                             # CandIdx CandVals Board ?
      ⊸(≡(Deduce ⌝⊸⊡) ¤⊙⊙¤)             # NewBoards OldBoard ?
      ⟜(⍚⌟(PendingEdges ⤚FilledCoords)) # NewBoards PendingEdges ?
    )
    ⍚⌞₂State
  )
)

PrintTime State.Board °□⊢ ⍢(⊂ DFS °□°⊂|¬Solved °□⊢) {State₀}
