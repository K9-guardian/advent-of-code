Input ← ⊜□ ⊸≠@\n &fras "input/d4.txt"

# ? Barcode
MinLen ← (
  ⊂ "?" # normalize with question mark
  ⧻◴    # number of unique chars
  -₁    # question mark is not printable
  ↥₁    # handle full question mark string
)

# PaddedBarcode ? Len Barcode
Pad ← (
  # PadAmt = (Len(Barcode) mod Len) - Len
  ⊸(-⊃(∘|◿ ⊙⧻)) # PadAmt Barcode ? Len Barcode
  ⬚@?⌝↘         # pad barcode with question marks
)

# ? Len Barcode
ValidInstrLen ← (
  # reshape PaddedBarcode with (Len(PaddedBarcode)/Len)_Len
  ↯ ⊂∞ ⟜Pad         # ReshapedBarcodes ? Len Barcode 
  /↧≡(≍⊸↻₁ ▽⊸≠@?) ⍉ # check validity
)

# Len ? Barcode
MinInstrLen ← (
  ⊸MinLen              # MinLen Barcode ? Barcode
  ⍢(+₁|¬ValidInstrLen) # Len Barcode ? MinLen Barcode
  ⊙◌                   # Len ? Len Barcode
)

/+ ≡◇MinInstrLen Input
## 7984

MinInstrLen /◇⊂ Input
## "Maximum execution time exceeded"
