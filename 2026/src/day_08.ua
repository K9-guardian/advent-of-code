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
  ⊸≥⧻Seed # check if we can index into Seed
  ⨬(∘
  | ⊸(
      °TriSum  # solve N(N-1)/2 + len(Seed) = Idx0
      ⌊+₁      # strictly greatest next integer
      ⊂ ⟜+₁    # [N N+1] ?
      ⊸TriSum  # [SliceL SliceR] [N N+1] ?
      ⊓(-₁⊣|⊢) # SliceR-1 N ?
    )
    ⊃(˜-⊙⋅∘|-₁⋅∘) # (SliceR-1)-Idx N-1 ? SliceR-1 N Idx
    +
  )
)

˜⊏Seed ⍥IdxProv ∞ -₁+PasswordStart⇡PasswordLength
