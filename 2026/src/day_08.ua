# hardcoding the input again...

Seed           ← "pwbtjcvn"
PasswordStart  ← 1344
PasswordLength ← 16

Password ← ∧(↘₁ ˜⊂ ⊸(⇌↙)) ⇡₁-₁PasswordStart Seed
↙PasswordLength Password

# Okay, I think I have a strategy for figuring out the password.
# First, we have an index we want to find X.
# We start with figuring out the "slice" the index resides in.
# The "slice" is segment that gets copied and reversed.
# We index into here with the left endpoint to find the starting point of the next slice.
# This will be the same length, and we map X to its position in this new slice.
# The slice will be reversed, so we need to calculate new position.
# From there, we should be able to find a new slice, and recurse.

PasswordStart ← +100000000000000 1344

# N ? N₀
TriSum ← +⧻Seed ÷₂ × ⊸-₁

# Idx₀ ? Idx
IdxProv ← (
  # IdxN = N(N-1)/2 + len(Seed)
  # M = N + 1
  # IdxM = M(M-1)/2 + len(Seed)
  # SliceDist = (IdxM-1)-Idx
  # IdxO = N + SliceDist
  ⊸≥⧻Seed
  ⨬(∘
  | +⊃(˜-⊙⋅∘|-₁⋅∘) ⊸(⊓(-₁⊣|⊢) ⊸TriSum ⊂ ⟜+₁ ⌊+₁ °TriSum)
  )
)

˜⊏Seed ⍥IdxProv ∞ -₁+PasswordStart⇡PasswordLength
