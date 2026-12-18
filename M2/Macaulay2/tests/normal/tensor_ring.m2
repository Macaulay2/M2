A = QQ[a,b]
B = QQ[x,y,z]
C = tensor(A,B,Degrees=>{{1,1},{1,2},{1,3},{0,1},{1,-3}},DegreeRank=>2)
assert( degrees C === {{1, 1}, {1, 2}, {1, 3}, {0, 1}, {1, -3}} )

-- tensor products
A = QQ[vars(0..2)]
B = QQ[x,y,Degrees=>{2:{0,1}}]
A ** B
B ** A
tensor(A,B,Degrees=>{5:{1,2,3}})
assert( degrees oo === {{1, 2, 3}, {1, 2, 3}, {1, 2, 3}, {1, 2, 3}, {1, 2, 3}} )

A = QQ[vars(0..2),DegreeRank=>3]
describe A
toExternalString A
A = QQ[vars(0..2),DegreeRank=>2]
D = A ** A
assert( degrees D === {{1, 0, 0, 0}, {0, 1, 0, 0}, {0, 1, 0, 0}, {0, 0, 1, 0}, {0, 0, 0, 1}, {0, 0, 0, 1}} )
tensor(A,A,MonomialOrder=>Eliminate numgens A)
E = tensor(A,A,DegreeRank=>6)
assert( degrees E === {{1, 0, 0, 0, 0, 0}, {0, 1, 0, 0, 0, 0}, {0, 0, 1, 0, 0, 0}, {0, 0, 0, 1, 0, 0}, {0, 0, 0, 0, 1, 0}, {0, 0, 0, 0, 0, 1}} )

F = tensor(A,A, Degrees => degrees A | degrees A)
assert( degrees F == {{1, 0}, {0, 1}, {0, 1}, {1, 0}, {0, 1}, {0, 1}} )

kk = ZZ/101
A = kk[a,b]
B = kk[c,d,e]
C = tensor(A,B,MonomialOrder=>Eliminate numgens A)
assert(leadTerm(C_0 + C_4^5) == C_0)
C = tensor(A,B,MonomialOrder=>GRevLex)
assert(leadTerm(C_0 + C_4^5) == C_4^5)
assert(degrees tensor(A,B,Degrees=>{5:1}) == toList(5:{1}))
describe tensor(A,B,WeylAlgebra=>{a=>c}) -- ignores it
assert(degrees tensor(A,B,DegreeRank=>3) == {{1,0,0},{0,1,0},{0,0,1},{0,0,1},{0,0,1}})
describe(C = tensor(A,B,Inverses=>true,MonomialOrder=>RevLex)) -- allowed, but not appropriate here

describe tensor(A,B,Weights=>{1,2,3,4,5}) -- ignored?
C = tensor(A,B,Global=>false)
assert((options C).Global === false)
describe(C = tensor(A,B,SkewCommutative=>true)) -- ignored
