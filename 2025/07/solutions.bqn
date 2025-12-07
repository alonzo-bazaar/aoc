# idea: beam map over time
# then to see how many times a beam split
# and that with the splitter map, shifted by one up in time

# now, to actually get that beam map over time
BeamFuture ← {old𝕊sis: # splitter indices, old beam state
    sbs ← old ∧ sis    # split beam indices
	(¬sis) ∧ old ∨ («sbs) ∨ (»sbs)
}

# TODO: how the fuck does scan work on higher dimensional arrays?
Sol1 ← {
    ls ← •FLines 𝕩 
    splitters ← =⟜'^'¨ ls
    initial ← 'S'=⊏ls
    beamhist ← initial BeamFuture` splitters
    beamsplits ← beamhist ∧ («splitters)
    +´+´beamsplits
}

BeamFutures ← {old𝕊sis: # splitter indices, old beam state
    # beam state is an array of indices
    # where every index is: how many ways did the particle
    # have to get here?

    sba ← sis ∧ old    # split beam amounts
	(¬sis) ∧ old + («sba) + (»sba)
}

Sol2 ← {
    ls ← •FLines 𝕩 
    splitters ← =⟜'^'¨ ls
    initial ← 'S'=⊏ls
    beamhist ← initial BeamFutures` splitters

    +´ ¯1⊑ beamhist

    # this also works
    # beamsplits ← beamhist ∧ («splitters)
    # 1+ +´+´beamsplits

    # idk why the +1 at the end
    # I tried it without it first on the toy input
    # got 39 instead of 40
    
    # thought
    # > wouldn't it be funny if I immediately got it right
    # > and was just off by one for no reason?
    
    # so I ran it on the real input, added one,
    # and submitted that as a "why not" test
    # it was correct :|
}
