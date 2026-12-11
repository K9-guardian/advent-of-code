Input ← =@# ⊜∘ ⊸≠@\n &fras "input/d3.txt"

NumSquaresBetweenRows ← (
  ⊃(/-)(/× ˜⊏ Input) # get column length and row intersect
  ⊸⬚0↻               # shift row intersect by column length
  /+ ×               # count candidates
)

⇡⧻Input # [0..n]
⧅< 2    # n choose 2
≡NumSquaresBetweenRows
/+
## 331

# Errors if index is negative
StrictPick ← (
  ⟜(˙⍤ /× ≥0♭)
  ⊡
)

EdgeFormsSquare ← (
  ⊸/-                        # push edge vector
  ×1_¯1 ⇌                    # rotate edge vector 90 deg right
  ≡⌞+                        # add edge vector to coords
  ⍣(/× (˜StrictPick Input))0 # check if results exist
)

⊚Input    # list of coordinates
⧅< 2      # n choose 2
▽⊸≡(⊣ />) # filter for x0 < x1
≡EdgeFormsSquare
/+
## "Maximum execution time exceeded"
