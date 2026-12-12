Input ← ⊜⋕ ⊸≠@\n &fras "input/d1.txt"

UniqueIds      ← ◴ Input
UniqueIdCounts ← ⊕⧻ ⊸⊛ Input

ThreeCommonIds! ← ⊏ ↙3 ^0UniqueIdCounts UniqueIds

ThreeMostCommonIds ← ThreeCommonIds!⍖
/× ThreeMostCommonIds
## 36376469 

ThreeLeastCommonIds ← ThreeCommonIds!⍏
/× ThreeLeastCommonIds
## 284762202 
