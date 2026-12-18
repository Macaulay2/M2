-- A semilinear map must carry the source relations to target relations.
A = QQ[t,u]
g = map(A,A,{u,t})
X = coker matrix{{t}}
Y = coker matrix{{u}}
assert isWellDefined map(Y,X,g,{{1_A}})
assert not isWellDefined map(X,X,g,{{1_A}})

-- Implicit syzygies of the ideal must also be transported.
I = module ideal(t,u)
assert isWellDefined map(I,I,g,{{0,1},{1,0}})
assert not isWellDefined map(I,I,g,id_(cover I))

-- Repeated blocks, then two different blocks.
assert isWellDefined map(Y^4,X^4,g,id_(A^4))
assert not isWellDefined map(X^4,X^4,g,id_(A^4))
M = X ++ Y
assert isWellDefined map(M,M,g,{{0,1},{1,0}})
assert not isWellDefined map(M,M,g,id_(A^2))

-- A free source still requires a valid scalar map.
Q = A/(t-u)
p = map(A,Q,{A_0,A_1})
assert not isWellDefined map(A^1,Q^1,p,{{0_A}})
