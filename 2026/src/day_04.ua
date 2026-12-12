Input ← ⊜□ ⊸≠@\n &fras "input/d4.txt"

OneHot ← (
  ↥ ⊃(= "roygbv")(=@?)
)

MinChars ← (
  ⊂ "?" # normalize with question mark
  ⧻◴
  -₁ # question mark is not printable
  ↥₁ # handle question mark string
)

# PaddedBarcode ? Length Barcode
Pad ← (
  ⊸(-⊃(∘)(◿ ⊙⧻)) # PadAmt Barcode ? Length Barcode
  ⬚(OneHot @?)⌝↘ # PaddedBarcode ? PadAmt Barcode
)

# IsLengthEnough ? Length Barcode
ValidInstrLength ← (
  ⟜Pad # Length PaddedBarcode ? Length Barcode 
  # reshape PaddedBarcode with (Length(PaddedBarcode)/Length)_Length_6
  ⊸(˜⊂ 6 ⊃[÷ ⊙⧻|∘]) # ReshapeArray PaddedBarcode ? Length PaddedBarcode
  ↯                 # ReshapedBarcodes ? ReshapeArray PaddedBarcode
  /×                # Intersections ? ReshapedBarcodes
  /× >0 ≡/+         # check validity
)

# Length ? Barcode
MinInstrLength ← (
  ⊸MinChars                 # MinChars Barcode ? Barcode
  ⊙≡OneHot                  # MinChars Barcode ? MinChars Barcode
  ⍢(+₁)(¬ ValidInstrLength) # Length Barcode ? MinChars Barcode
  ⊙◌                        # Length ? Length Barcode
)

/+ ≡◇MinInstrLength Input
## 7984

MinInstrLength /◇⊂ Input
## 1999
