SplitOn ← {𝕨((¬-˜⊢×·+`»⊸>)∘≠⊔⊢)𝕩}

# read data and operators form file
Sol1 ← {
    d‿o ← (¯1⊸↓⋈¯1⊸⊑) •Flines 𝕩 # read from file
    
    # preprocessing
    # data becomes rows of operands
    d ⍉∘(>∘(•ParseFloat¨¨∘(' '⊸SplitOn¨)))↩
    # operators become... a vector of operators
    o >∘(' '⊸SplitOn)↩
    
     o ⋈˘ d
    
    +´ o (("*+"˙⊒⊣)◶(×´∘⊢)‿(+´∘⊢))˘ d
}

Sol1 "toyinput"
Sol1 "input"


Sol2 ← {
    d‿o ← (¯1⊸↓⋈¯1⊸⊑) •Flines 𝕩
    
    # preprocessing
    
    # operands are more or less the same
    # but we don't enclose because
    o ' '⊸SplitOn↩
    
    # for the data
    # we can't just SplitOn anymore, as some spaces now matter
    # mask to see which columns will matter even if space
    m ← ∨´ ∊⟜('0'+↕10)¨ d
    
    # mark all actually useless spaces with '-' marks
    dm ← '-'⎉0⌾((¬m)⊸/)¨ d
    
    # from there we can actually split the columns off
    dc ← <˘⍉> '-'⊸SplitOn¨ dm
    
    # since every column is homogenous we can simply transpose
    # a column written in cephalopod math into a row of numbers
    # written in human math, we may then parse each row by just...
    # calling parse on the rows (we need to remove spaces first tho)
    opc ← {(•ParseFloat∘(' '⊸≠⊸/))˘ ⍉>𝕩}¨ dc
    
    # various operand columns are likely to have different lengths
    # meaning opc can't be all nice and enclosed anymore, we need a
    # list of lists
    +´ o (("*+"˙⊑∘⊐⊣)◶(×´∘⊢)‿(+´∘⊢))¨ opc
}

Sol2 "toyinput"
Sol2 "input"
