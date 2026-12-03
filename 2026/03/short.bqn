a←>•Flines "input"

# globals (sorry slack)
h‿w ← ≢a
is  ← /'#'=⥊a
xs  ← w|is
ys  ← ⌊is÷w

# number squares whose top-right corner is at index i in ⥊a
SF ← {i𝕊a :
    lw  ← w-w|i      # leftover width
    lh  ← ⌈w÷˜i-˜w×h # leftover height
    l   ← lw⌊lh      # leftover
    {
        𝕊@: 0=l ? 0 ;
        𝕊@: 1-˜ +´ (∧´⊑=1⊸↓)¨ <˘ ⍉ > ⊏⟜(⥊a)¨ {i+𝕩×↕l}¨0‿1‿w‿(w+1)
    }@
}
# solution to part 1
S1 ← { 𝕊a: +´ SF⟜a¨ (/ '#'=⥊a) }

# number of tilted ABCD squares where the A corner is at index avi⊏is
# having B.x > A.x and B.y > A.y
# and A->B->C->D is clockwise
# (the latter two constraints are to avoid double counting)

# this counts only tilted squares, we'll use S1 together with this
# function to count both tilted *and* rectilinear squares, which should
# be all squares
TSLA ← { a𝕊avi:
    ai‿ax‿ay ← avi⊸⊑˜¨ is‿xs‿ys

    bis ← / (xs > ax) ∧ (ys > ay)    # indices for candidate Bs
    bxs ← bis ⊏ xs ⋄ bys ← bis ⊏ ys  # coords of candidate   Bs

    ab_dxs ← bxs - ax ⋄ ab_dys ← bys - ay # deltas between A and the Bs
                                          # (to compute C and D coords)

    # given that A, that B, and our constraints, where are C and D?
    cxs ← bxs - ab_dys ⋄ cys ← bys + ab_dxs
    dxs ←  ax - ab_dys ⋄ dys ←  ay + ab_dxs

    # remove any C-D pair for which C or D is out of bounds
    vcd_is ← /∧´ ⟨(0⊸≤∧w⊸>) cxs, (0⊸≤∧w⊸>) dxs,
                  (0⊸≤∧h⊸>) cys, (0⊸≤∧h⊸>) dys⟩

    vcxs←vcd_is⊏cxs ⋄ vcys←vcd_is⊏cys
    vdxs←vcd_is⊏dxs ⋄ vdys←vcd_is⊏dys

    # indices of valid Cs and Ds into ⥊a
    vcis ← vcxs + vcys × w ⋄ vdis ← vdxs + vdys × w

    # if they're both # then we have a square, sum all squares we got
    +´ ('#'=vcis⊏⥊a) ∧ ('#'=vdis⊏⥊a)
}

# solution to part 2
S2 ← { 𝕊 a:
   (S1 a) +´ a⊸TSLA¨ ↕≠is
}
