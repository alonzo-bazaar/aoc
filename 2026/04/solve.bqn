# unique letters

# permutations
# far longer and slower than the bqncrate implementation
# but I like how haskell-y this looks, so I'm gonna keep it
PS ← { 𝕊a : 1≥≠a ? ⋈a ;
       𝕊a : 2=≠a ? a ⋈ ⌽a ;
       𝕊a : h ← ⋈⊑a ⋄ ts ← 𝕊 1↓a ⋄ ∾˝ ts {t𝕊i : (i↑t) ∾ h ∾ (i↓t)}⌜ ↕≠a
     }

# permutations block
PSB ← ∧∘>∘Ps

# I don't know why I did that, what I needed was all strings of a given
# length containing only letters from a given alphabet
# l𝕊a: length 𝕊 alphabet
S ← { l𝕊a : 0≥l ? ⟨⟩ ;
      l𝕊a : 1=l ? ⋈¨ a ;
      l𝕊a : p ← (l-1)𝕊a ⋄ ∾´{𝕩⊸∾¨ p}¨a
}


≠a ← •Flines "input"
≠b ← ∾´a

# test barcode against repeatable command
T ← { bc𝕊cmd: ∧´ '?'= bc /˜ ¬bc=cmd⥊˜≠bc }

# minimul length for given barcode
ML ← {
   𝕊bc: 1≥+´'?'≠bc ? 1 ;
   𝕊bc:
   al ← ∧ ⍷'?'⊸≠⊸/ bc # alphabet, unique letters
   { 𝕊al‿bc‿l : l > 6 ? "fuck" ;
     𝕊al‿bc‿l : ∨´ bc⊸T¨ l S al ? l ;
     𝕊al‿bc‿l : 𝕊al‿bc‿(l+1)
   } al‿bc‿(≠al)
}

≠gaps ← -˜˝˘ 2↕  / 'g' = b
⊑ / {gaps ≡ (≠gaps) ⥊ 𝕩↑gaps}¨ 1+↕2000

# part 1 solution
# ---------------
+´ ML¨ a

# part 2 solution
# ---------------
AllEq ← { 0=≠𝕩 ? 1 ; (∧´⊑=1⊸↓)𝕩 }

# the function below tests a number against b
# I just  / {check}¨ (offset + ) ↕1000 until I got one that worked
# there's no *programmatic* answer for p2 in here, just a repl fuckery one
b⊸{ b𝕊c :
    ms ← {(≠b) ⥊ 1⌾(𝕩⊸⊑) c⥊0}¨ ↕c
    ∧´ AllEq¨ '?'⊸≠⊸/¨ /⟜b¨ ms
} 1628
