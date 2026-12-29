# Input ← ⊜∘ ⊸≠@\n &fras "input/d9.txt"

# Input ← [
#   "...#.."
#   "......"
#   "F...F."
#   "L..7.."
#   "......"
#   "...#.."
# ]

Input ← [
  ".........."
  ".|.F..|..."
  "..|....-.."
  "...L.F-..J"
  "L...#...-."
  ".....-...|"
  "..7#L..|.."
  "|........."
  "..||..-.-."
  ".........."
]

# match the order of A₂
West  ← [1 0 0 0]
North ← [0 1 0 0]
East  ← [0 0 1 0]
South ← [0 0 0 1]

Chars ← "#.|-F7LJ"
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
# Let's use 1 = open, 0 = blocked.
# If we sum the neighbors and take the absolute value, we get 2 if we have enough information to deduce the trace.
# It will either be 2 1s or 2 -1s with 2 0s.
# The 0s will fix to the opposite to be a direction.

# Trace ? Trace Neighbors
FillTrace ← (
  ⊸=@. # fill in "." traces
  ⨬(∘
  | ◌                    # Neighbors ? _ Neighbors
    ⊡ ↻₂≡˙⊟ ⇡4 CharToDir # get values for each side
    ↥ ∩(=₂/+) ⊸⊃(=₀|=₁)  # check if we can deduce value
    ⨬(@.
    | ⊸⊃(=NaN|¬ ⊢▽ ⊸⧆ ▽ ⊸(≠NaN)) # ZeroIdx FillVal Neighbors ? Neighbors
      # fill value is the opposite of the mode (not counting NaN)
      DirToChar ⌝⊸▽
    )
  )
)

Deduce₀ ← ⍥(≡₋₂FillTrace ⟜(⍉ ⬚@#↻A₂)) ∞

PosFactors ← ⊞+ ⊃(+₁|×₁₀₀₀) ⇡⧻Input

/+♭ ×PosFactors ≡₁CharToMicros Deduce₀ Input

# For part 2, it looks like we need to backtrack.
# We want to guess a trace and then continue deducing.
