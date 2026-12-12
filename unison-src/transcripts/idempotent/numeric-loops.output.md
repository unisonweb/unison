Exception when running numeric-loops.md: user error (Loop.IR: the evaluator and the C backend disagree on
program (p0 : InWord, p1 : InWord, v4 : InBuffer 1)
  loop p1 times
    v1 = index
    v2 = plan?(v1)  : Bool
    v3 = until v2  : Bool
    leave where not v3 (until v2)
    append v4 p0 where true
    finish 
  results 
)