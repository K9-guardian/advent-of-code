Input ← ⊜⋕ ⊸≠@\n &fras "input/d1.txt"

UniqueIds      ← ◴ Input
UniqueIdCounts ← ⊕⧻ ⊸⊛ Input

ThreeCommonIds! ← ⊏ ↙₃ ^0UniqueIdCounts UniqueIds

ThreeMostCommonIds ← ThreeCommonIds!⍖
/× ThreeMostCommonIds

ThreeLeastCommonIds ← ThreeCommonIds!⍏
/× ThreeLeastCommonIds
