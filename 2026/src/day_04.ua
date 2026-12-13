Input ← ⊜□ ⊸≠@\n &fras "input/d4.txt"

Equiv ← ↥ ⊃(=)(↥ ∩(=@?))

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
  ⊸(-⊃(∘)(◿ ⊙⧻)) # PadAmt Barcode ? Len Barcode
  ⬚@?⌝↘          # pad barcode with question marks
)

# ? Len Barcode
ValidInstrLen ← (
  ⟜Pad # Len PaddedBarcode ? Len Barcode 
  # reshape PaddedBarcode with (Len(PaddedBarcode)/Len)_Len
  ↯ ⊸(⊃[÷ ⊙⧻|∘])     # ReshapedBarcodes ? Len PaddedBarcode
  /↧ ≡(/↧/Equiv) ⧈₂∘ # check validity
)

# Len ? Barcode
MinInstrLen ← (
  ⊸MinLen                # MinLen Barcode ? Barcode
  ⍢(+₁)(¬ ValidInstrLen) # Len Barcode ? MinLen Barcode
  ⊙◌                     # Len ? Len Barcode
)

/+ ≡◇MinInstrLen Input
## 7686

MinInstrLen /◇⊂ Input
## 1999
