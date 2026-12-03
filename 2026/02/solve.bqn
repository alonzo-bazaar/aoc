i ← •Fchars "input"
S1 ← {n ← "roygbv" ⊐ 𝕩 ⋄  +´ (6×0⊸≥)⊸+ (⊑n) ∾ (1⊸↓ - ¯1⊸↓) n}
S2 ← {
    rn ← "roygbv" ⊐ 𝕩 # "raw n"
    n ← (⍋ rn ⊏ 0‿5‿4‿3‿2‿1) ⊏ rn
    +´ (6×0⊸≥)⊸+ (⊑n) ∾ (1⊸↓ - ¯1⊸↓) n
}

S1 i # part 1 solution
S2 i # part 2 solution
