Input ← =@# ⊜∘ ⊸≠@\n &fras "input/d3.txt"

# ? RowPair
NumSquaresBetweenRows ← (
  ⊃(/-)(/× ˜⊏ Input) # ColumnLength RowCross ? RowPair
  ⊸⬚0↻               # RowCrossShift RowCross ? ColumnLength RowCross
  /+ ×               # NumIntersections ? RowCrossShift RowCross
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

# ? ABCoordPair
EdgeFormsSquare ← (
  ⊸/-                        # Edge ABCoordPair ? ABCoordPair
  ⍜⊢¯ ⇌                      # EdgeRot90 ? Edge
  ≡⌞+                        # CDCoordPair ? EdgeRot90 ABCoordPair
  ⍣(/× (˜StrictPick Input))0 # check if C and D exist
)

⊚Input    # list of coordinates
⧅< 2      # n choose 2
▽⊸≡(⊣ />) # filter x0 < x1
≡EdgeFormsSquare
/+
## "Maximum execution time exceeded"
