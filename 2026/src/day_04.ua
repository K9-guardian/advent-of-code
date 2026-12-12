Input ← ⊜□ ⊸≠@\n &fras "input/d4.txt"

OneHot ← (
  ↥ ⊃(= "roygbv"|=@?)
)

MinChars ← (
  ⊂ "?" # normalize with question mark
  ⧻◴
  -1 # question mark is not printable
  ↥1 # handle question mark string
)

# PaddedBarcode ? Barcode Length
Pad ← (
  # PadAmt = (Length(Barcode) mod Length) - Length
  ⤚(˜- ⊸˜◿ ⊓(⧻)(∘)) # PadAmt Barcode ? Barcode Length
  ⬚(OneHot @?)⌝↘    # PaddedBarcode ? PadAmt Barcode
)

# IsLengthEnough ? Barcode Length
ValidInstrLength ← (
  ⤙Pad # Length PaddedBarcode ? Barcode Length
  # reshape PaddedBarcode with (Length(PaddedBarcode)/Length)_Length_6
  ↯ ⊃(˜⊂6 ⊃[÷ ⊙⧻|∘])(⋅∘) # ReshapedBarcodes ? Length PaddedBarcode
  /×                     # Intersections ? ReshapedBarcodes
  /× >0 ≡/+              # check validity
)

# Length ? Barcode
MinInstrLength ← (
  ⊸MinChars
  ⊙≡OneHot
  ⍢(+1)(¬ ˜ValidInstrLength)
  ⊙◌
)

/+ ≡◇MinInstrLength Input

MinInstrLength /◇⊂ Input
