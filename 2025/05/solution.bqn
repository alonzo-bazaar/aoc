SplitOn ← {𝕨((¬-˜⊢×·+`»⊸>)∘≠⊔⊢)𝕩}

ParseFile ← {
	# Split on empty line
    r‿i ← +`∘(⟨⟩⊸≡¨)⊸⊔ •FLines 𝕩
    i •ParseFloat¨∘(1⊸↓)↩ # IDs in file
	r •ParseFloat¨¨∘('-'⊸SplitOn¨)↩ # valid ranges in file

	r‿i
}

Sol1 ← {
    r‿i ← ParseFile 𝕩
    +´∨˝ r {a‿b𝕊i: (i≥a)∧(i≤b)}⌜ i
}

Sol1 "toyinput"
Sol1 "input"

# under can do tag sort as well now?
# damn das busted, I love under

Sol2 ← {
    r‿i ← ParseFile 𝕩

    sr ← ∧⌾(1⊸⊑¨) r # sorted ranges (by range end id)
    
    # when, given two contiguous (in the sort) ranges a->b c->d
    # change a into c
    # this doesn't add or remove any viable IDs
    # (a‿b like c‿b are both contained in c‿d)
    # but makes them sorted by range start id as well
    sr ⌊`⌾⌽⌾(⊑¨)↩
    
    # we can now split adjacent ranges so that
    # no two adjacent ranges overlap
    # (the b+1 is because range end id is part of the range)
    dj ← {a‿b𝕊c‿d : (c⌈b+1)‿d}` sr
    
    # and return the sum of all (disjoint) range magitudes
    +´ ¬˜´¨ dj
}

S2D ← {
    # eternally confused at what the fuck did I do wrong
    # I just thought "fuck it, let's see how the gods did it"
    # so this is a (bad) reimplmenetation of the logic in
    # dzaima's solution to see if I'm stupid or if the universe is

    r‿i ← ParseFile 𝕩 
    r ∧∘>↩
    rs‿re ← <˘ ⍉r
    re ↩ (⌈`re) ⌊ 1-˜(∞«rs)
    +´ re¬¨rs
}

S2DR ← {
    # same as S2D but I sort ranges by end
    # basically massage dzaima's logic into what I was trying to do
    # while trying to keep it with a right result
    # so I can compare it to my logic by the end of it

    r‿i ← ParseFile 𝕩
    r {∧⌽˘>𝕩}↩
    re‿rs ← <˘ ⍉r
    rs ↩ (⌊`⌾⌽rs) ⌈ (0»(re+1))
    +´ re¬¨rs
}



Sol2 "toyinput"
Sol2 "input"

r‿i ← ParseFile "input"
# r 10⌾(⊑∘⊑)↩

sr ← ∧⌾(1⊸⊑¨) r
sr ⌊`⌾⌽⌾(⊑¨)↩
# dj ← {a‿b𝕊c‿d : (c⌈b+1)‿d}` sr
dj ← {a‿b𝕊c‿d : (c⌈b+1)‿d}` sr
+´ ¬˜´¨ dj

# proviamo a farla un po' più brutale
