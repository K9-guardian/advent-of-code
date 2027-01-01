Input ← ⊜□ ¬⊸⌕"\n\n" &fras "input/d10.txt"

# ? Str
StrToRegion ← ⊜∘ ⊸≠@\n

# ? Coord Region
Neighbors ← (
  ≡⌟+A₂ # Neighbors ?
  ⤚⊡    # Tiles Neighbors ?
  ▽ ≠@# # remove "#" neighbors
)

# ? Region
RobotCoords ← ⊚ =@@

# ? RobotCoord Region
RobotPath ← ⊢path(Neighbors|=@S ⊡)

/× ≡◇(/+ ≡⌟(-₁⧻RobotPath) ⊸RobotCoords StrToRegion) Input
