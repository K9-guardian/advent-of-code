Input ← ⊜⋕ ⊸≠@\n &fras "input/d1.txt"

UniqueIds      ← ◴ Input
UniqueIdCounts ← ⊕⧻ ⊸⊛ Input

ThreeMostCommonIds ← ⊏ ↙3 ⍖UniqueIdCounts UniqueIds
/× ThreeMostCommonIds
## 36376469 

ThreeLeastCommonIds ← ⊏ ↙3 ⍏UniqueIdCounts UniqueIds
/× ThreeLeastCommonIds
## 284762202 
