-- recoverSolution of a failed result is {}.
R = QQ[x,y];
assert(recoverSolution solveSOS(x^2*y^2 - 1) == {})
assert(recoverSolution solveSOS(x^3) == {})
