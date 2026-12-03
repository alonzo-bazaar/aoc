# do I have to mst this?
# I think I have to mst this
# ok I don't have to mst this (yet)

# distanza di tutto con tutto?

SplitOn ← {𝕨((¬-˜⊢×·+`»⊸>)∘≠⊔⊢)𝕩}

# very not array oriented
CliqueSplit ← {
	(0≠≠𝕩)◶⟨⟨⟩,
	{
        mask ← ∨´˘∨´˘ (⊑𝕩)⊸(∨˝∨´∘∊⌜)¨ (1↓𝕩)
	    mask 1⊸∾↩
	    (+´mask)‿((¬mask)/𝕩)
	}⟩𝕩
}
CliqueSplits ← {
	(0≠≠𝕩)◶⟨⟨⟩,
	{
        a‿b ← CliqueSplit 𝕩
	    a∾CliqueSplits b
	}⟩𝕩
}

ApplyLink ← { link𝕊circuits:
    # all circuits link belongs to
	belong ← link⊸(∨´∘∊○⥊)¨ circuits

    # new circuit which will contain link
	new ← link ∾ (⟨⟩ ∾´ belong/circuits)

    # new circuits (now with link added)
	(¬belong⊸/circuits) ∾ new
}

points ← •ParseFloat¨¨ ','⊸SplitOn¨ •Flines "toyinput"
distpairs ← 400‿∘ ⥊ {(√ 2⋆˜ +´ 𝕨-𝕩)‿𝕨‿𝕩}⌜˜ points
neqpairs ← {0≠⥊⊑¨𝕩}⊸/ distpairs
nearest ← ∊⊸/ ∧¨ 1⊸↓¨ 20↑ ∧ neqpairs

(2⊏nearest) ApplyLink (1⊏nearest) ApplyLink (⊏nearest) ApplyLink ⟨⟩

# get the 20 closest, half of which will be duplicates
# then remove the duplicates
