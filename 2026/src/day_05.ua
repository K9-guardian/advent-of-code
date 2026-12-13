Replace‼ ← ⍜°⋕(⍜▽(⋅(+@0^1)) ⊸=(+@0^0))

Neighbors ← (
  # hardcoding because im lazy
  ⊃[+₆×₁₀|×₈|+₉×₁₀|°⊥₁₀⊥₈|⌊÷₁₀|×₉|⌊÷₃|Replace‼0 5|Replace‼1 9]
  ⍜▽(⋅0) ⊸>₉₉₉₉ # replace with 0 to avoid boxing
)

/+ ⍥₃(◴♭ ≡Neighbors) 0
## 29224

/+ ⍥(⍆◴♭ ≡Neighbors) ∞ 0 # sort for fixed point
## 38184659
