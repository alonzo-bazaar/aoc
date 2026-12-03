a←>•Flines "input"

# a is kinda processed as a global variable
# this is indeed mildly ugly

# this is mostly because I have these globals I use in the solution to part 2
# since they're shared between a lot of calls and I didn't want to recompute em or pass em all the time
# sorry slack :(

h‿w ← ≢a
is  ← /'#'=⥊a
xs  ← w|is
ys  ← ⌊is÷w

# example input
# a←["#######"
#    "#######"
#    "#######"
#    "#######"
#    "#######"
#    "#######"
#    "#######"]

# part 1
# ------

# squares starting from
# (number of squares for which i indexes the top right corner)
# this function assumes that '#'=i⊑⥊a (ergo the 1-˜ in the final block)
SF ← {i𝕊a : # index (into flat array) and array (not flat)
    h‿w ← ≢a
    lw ← w-w|i # leftover width, how much furhter can we go to the right
    lh ← ⌈w÷˜i-˜w×h # leftover height
    l ← lw⌊lh # leftover
    {
        𝕊@: 0=l ? 0 ;
        𝕊@: 1-˜ +´ (∧´⊑=1⊸↓)¨ <˘ ⍉ > ⊏⟜(⥊a)¨ {i+𝕩×↕l}¨0‿1‿w‿(w+1)
    }@
}
# solution for day 1 may then be defined in terms of SF
S1 ← { 𝕊a: +´ SF⟜a¨ (/ '#'=⥊a) }

# part 2
# ------

# take forest array and index of A vertex into the is,xs,ys globals
# (ie, any and every i∊↕≠is)
#
# A vertex into a squared like thus (in normal cartesian coords)
# + B - +
# |     C
# A     |
# + - D +
# 
# to avoid double counting any squares we'll only consider ABCD squares where
# the x and y coordinates of B are both strictly greater than those of A
# 
# so this is how they would appear in an example input:
#  ..#....  
#  ....#..  
#  .A....#  
#  ...B...  
#  D....#.  
#  ..C....  
#  ....#..

# tilted squares with leftmost in a
# note: not really leftmost, but fuck it
TSLA ← { a𝕊avi: # array, A vertex index
    #avi ← 1
    ai‿ax‿ay ← avi⊸⊑˜¨ is‿xs‿ys

    # indices (into is,xs,ys arrays) of candidate B vertices 
    bis ← / (xs > ax) ∧ (ys > ay)

    # get x and y coordinates of those candidate B vertices
    bxs ← bis ⊏ xs
    bys ← bis ⊏ ys

    # now compute candidate C and D coordinates
    # delta xs and ys between A and the candidate Bs
    # note: we know these are positive integers by how we picked candiate Bs
    ab_dxs ← bxs - ax 
    ab_dys ← bys - ay
    
    # C coords
    cxs ← bxs - ab_dys
    cys ← bys + ab_dxs

    # D coords
    dxs ← ax - ab_dys
    dys ← ay + ab_dxs

    # filter out any candidate C-D pair where C or D is out of forest bounds
    # valid C and D indices
    vcd_is ← /∧´ ⟨(0⊸≤∧w⊸>) cxs, (0⊸≤∧w⊸>) dxs, (0⊸≤∧h⊸>) cys, (0⊸≤∧h⊸>) dys⟩

    vcxs←vcd_is⊏cxs
    vcys←vcd_is⊏cys
    vdxs←vcd_is⊏dxs
    vdys←vcd_is⊏dys

    vcis ← vcxs + vcys × w
    vdis ← vdxs + vdys × w

    cs←vcis⊏⥊a
    ds←vdis⊏⥊a

    +´ (cs='#') ∧ (ds='#')
}

# solution to part 2
# ==================
S2 ← { 𝕊 a:
   # set the globals (sorry slack)
   h‿w ↩ ≢a
   is  ↩ /'#'=⥊a
   xs  ↩ w|is
   ys  ↩ ⌊is÷w

   # TSLA does not count rectilinear squares so we're gonna use S1 to count those
   # and TSLA to count only the tilted squares
   (S1 a) +´ a⊸TSLA¨ ↕≠is
}
