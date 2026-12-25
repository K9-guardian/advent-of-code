# hardcoding the input again...

Seed           ← "pwbtjcvn"
PasswordStart  ← 1344
PasswordLength ← 16

Password ← ∧(↘₁ ˜⊂ ⊸(⇌↙)) ⇡₁-₁PasswordStart Seed
↙PasswordLength Password

# Okay, I think I have a strategy for figuring out the password
# First, we have an index we want to find X.
# We start with figuring out the "slice" the index resides in.
# The "slice" is segment that gets copied and reversed.
# We can use a scan to figure out where that slice was copied from.
# The scan is essentially +PasswordLength\+⇡N. I think N here is ~sqrt(100000000000000).
#  There's maybe an optimization here, but also seems like we converge fast?
# We index into here with the left endpoint to find the starting point of the next slice.
# This will be the same length, and we map X to its position in this new slice.
#  (it will be reversed, so need to calculate new position).
# From there, we should be able to find a new slice, and recurse.

PasswordStart ← +100000000000000 1344

A ← 1
B ← 1
# C ? Idx
C ← ˜- ∩×₂ ⧻Seed

# https://www.uiua.org/tutorial/Tacit%20Code#reordering
PosQuad ← (
  ⊃⊙⋅∘⋅∘ # ? a c b
  ÷⊃(×2|-⤙(√ -×4⊓×˙×))
)
# N ? N₀
App ← +⧻Seed ÷₂ × ⊸-₁

# Idx₀ ? Idx
IdxProv ← (
  # Idx = N(N+1)/2 + len(Seed)
  # N = floor(-1 (+-) sqrtr(1-4(2len(Seed)-2Idx)))/2)
  # M = floor(1 (+-) sqrtr(1-4(2len(Seed)-2Idx)))/2)
  # IdxM = M(M+1)/2 + len(Seed)
  # SliceDist = (IdxM-1)-Idx
  # IdxO = N + SliceDist
  ⊸≥⧻Seed
  ⨬(∘
  | +⊃(˜-⊙⋅∘|-₁⋅∘) ⊸(⊓(-₁⊣|⊢) ⊸App ⊂ ⟜+₁ ⌊+₁ PosQuad 1 1 C)
  )
)

˜⊏Seed ⍥IdxProv ∞ -₁+PasswordStart⇡PasswordLength
