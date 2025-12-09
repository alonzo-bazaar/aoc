SplitOn ← {𝕨((¬-˜⊢×·+`»⊸>)∘≠⊔⊢)𝕩}
Sol1 ← {
    tiles ← •ParseFloat¨¨ ','⊸SplitOn¨ •FLines 𝕩
    ⌈´ ⥊ (×´∘(1⊸+)∘(|¨∘-))⌜˜ tiles
}

Sol1 "toyinput"
Sol1 "input"


# see note.org

# is edge horizontal?
Horp ← ⊑∘(=˝)∘(1⊸⊏˘)
# is edge vertical?
Verp ← ⊑∘(=˝)∘(⊏˘)

# for cut check
BetweenEx ← {b𝕊a‿c: ((a<b)∧(b<c)) ∨ ((c<b)∧(b<a))} # exclusive
BetweenFi ← {b𝕊a‿c: ((a≤b)∧(b<c)) ∨ ((c<b)∧(b≤a))} # first inclusive
BetweenLi ← {b𝕊a‿c: ((a<b)∧(b≤c)) ∨ ((c≤b)∧(b<a))} # last inclusive
BetweenIn ← {b𝕊a‿c: ((a≤b)∧(b≤c)) ∨ ((c≤b)∧(b≤a))} # inclusive

# does horizontal edge 𝕨 cut vertical edge 𝕩?
# 𝕨's y is between the ys of 𝕩
# 𝕩's x is between the xs of 𝕨 
Cuthp ← {⊑ (1⊏⊏𝕨)BetweenEx(1⊸⊏˘𝕩) ∧ ((⊏⊏𝕩)BetweenEx(⊏˘𝕨))}

# does vertical edge 𝕨 cut horizontal edge 𝕩?
Cutvp ← Cuthp˜

# count the first corner but not the second
# due to later wlog, 𝕨's horizontal and 𝕩 is vertical
# so it's similar to Cuthp but
# 𝕨's y is between the ys of 𝕩, or equal to that of ⊏𝕩
# 𝕩's x is between the xs of 𝕨,
# to account for extremes collition, it's between inclusive
Intersectp ← {⊑ (1⊏⊏𝕨)BetweenFi(1⊸⊏˘𝕩) ∧ ((⊏⊏𝕩)BetweenIn(⊏˘𝕨))}

tiles ← > •ParseFloat¨¨ ','⊸SplitOn¨ •FLines "input"
# one major cell per edge
# major cells of the major cells are the two corners of the edge
edges ← 1⍉(tiles)≍(1⌽tiles)

he ← Horp˘⊸/ edges # horizontal edges
ve ← Verp˘⊸/ edges # vertical edges

ValidRectangle ← {a𝕊c:
    b‿d ← <˘ ⌽⌾⊏⌾⍉  a≍c
    bin ← 2| +´ (0⌾⊑⊸≍b)⊸Intersectp˘ve
    din ← 2| +´ (0⌾⊑⊸≍d)⊸Intersectp˘ve
    cuth ← ∨´ ((a≍b)⊸Cuthp˘ve) ∨ (c≍d)⊸Cuthp˘ve
    cutv ← ∨´ ((a≍d)⊸Cutvp˘he) ∨ (c≍b)⊸Cutvp˘he
    (a≢c)∧bin∧din∧(¬cuth)∧(¬cutv)
}

pairs ← ⥊ ⋈⌜˜ <˘ tiles
validpairs ← > ValidRectangle´¨⊸/ pairs

⌈´ ×´¨ ((1⊸+)∘(|¨)∘(-˝))˘ validpairs

# debug utilities
# used interactively, so I usually go down here, eval, use, then remove
_debug ← {
    •Out "𝕨 is:" ⋄ •Out •Repr 𝕨
    •Out "𝕩 is:" ⋄ •Out •Repr 𝕩
    𝕨𝔽𝕩
}

# tests
## Cuthp
!(2‿2≍10‿2) Cuthp (5‿10≍5‿0)
!(10‿2≍2‿2) Cuthp (5‿10≍5‿0)
!(2‿2≍10‿2) Cuthp (5‿0≍5‿10)
!(10‿2≍2‿2) Cuthp (5‿0≍5‿10)
!0=(0‿0≍10‿0) Cuthp (5‿10≍5‿0)
!0=(10‿0≍0‿0) Cuthp (5‿10≍5‿0)
!0=(0‿0≍10‿0) Cuthp (5‿0≍5‿10)
!0=(10‿0≍0‿0) Cuthp (5‿0≍5‿10)

## Intersectp
### first counts
!(0‿0≍10‿0) Intersectp (5‿0≍5‿10)
!(10‿0≍0‿0) Intersectp (5‿0≍5‿10)
### second doesn't
!0=(0‿0≍10‿0) Intersectp (5‿10≍5‿0)
!0=(10‿0≍0‿0) Intersectp (5‿10≍5‿0)

## Cutvp
!(5‿10≍5‿0) Cutvp  (2‿2≍10‿2)
!(5‿10≍5‿0) Cutvp (10‿2≍2‿2)
!(5‿0≍5‿10) Cutvp (2‿2≍10‿2)
!(5‿0≍5‿10) Cutvp (10‿2≍2‿2)
!0=(5‿10≍5‿0) Cutvp (0‿0≍10‿0)
!0=(5‿10≍5‿0) Cutvp (10‿0≍0‿0)
!0=(5‿0≍5‿10) Cutvp (0‿0≍10‿0)
!0=(5‿0≍5‿10) Cutvp (10‿0≍0‿0)
