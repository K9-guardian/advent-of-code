Input ← ⊜⋕ ⊸≠@\n&fras "input/d1.txt"

PartOne            ← |0.0 
UniqueIds          ← ◴ Input
UniqueIdCounts     ← ⊕⧻ ⊸⊛ Input
ThreeMostCommonIds ← ⊏ ↙3 ⍖UniqueIdCounts UniqueIds
/× ThreeMostCommonIds
## 36376469 

PartTwo             ← |0.0 
UniqueIds           ← ◴ Input
UniqueIdCounts      ← ⊕⧻ ⊸⊛ Input
ThreeLeastCommonIds ← ⊏ ↙3 ⍏UniqueIdCounts UniqueIds
/× ThreeLeastCommonIds
## 284762202 
