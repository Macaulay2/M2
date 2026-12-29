TEST ///
Q = QQ[x,y]
D = minimalModel(ideal(x^2,x*y),EndDegree=>1)
A = aInfAlg(D,LengthLimit=>2)
C = complex A
assert(class A === AInfAlg and concentration C === (0,2))
assert(all({1,2},i -> C.dd_i == polyDifferential(i,D)))
E = C_1
ef = aInfOperation(A,{1,1}) * (E_0 ** E_1)
assert(ef != 0 and C.dd_2*ef == x^2*E_1-x*y*E_0)
assert(checkStasheff A and checkStasheff(A,2))
assert(try(aInfOperation(A,{1,2});false) else true)
assert(try(aInfAlg D;false) else true)
T = aInfAlg(D,LengthLimit=>3)
assert((complex T).dd_3 == polyDifferential(3,D))
assert((complex T).dd_3 * aInfOperation(T,{1,2}) != 0)
assert(aInfAlg(T,LengthLimit=>2) == A)
assert(try(aInfAlg(D,LengthLimit=>-1);false) else true)
assert(try(aInfAlg(D,LengthLimit=>2,TensorOrder=>1);false) else true)
///

TEST ///
-- The square of the torsion generator is a nonzero torsion class.
Q = QQ[x]
D = freeDGAlgebra(Q,{{2,3}})
U = underlyingAlgebra D
D = setDiff(D,{0_U},InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
J = dgIdeal(D,{sub(x,U)*U_0})
B = D/J
A = aInfAlg(B,LengthLimit=>4)
C = complex A
assert(ann C_2 == ideal x and ann C_4 == ideal x)
assert(degrees C_2 == {{3}} and degrees C_4 == {{6}})
T = C_2
f = aInfOperation(A,{2,2})
assert(isWellDefined f and f*(T_0 ** T_0) == (C_4)_0 and (C_4)_0 != 0)
assert(aInfOperation(A,{0,2}) * ((C_0)_0 ** T_0) == T_0)
assert(aInfOperation(A,{2,0}) * (T_0 ** (C_0)_0) == T_0)
assert(aInfOperation(A,{0,0,2}) == 0 and checkStasheff A and checkStasheff(sAInfAlg A))
E = B/dgIdeal(B,{(underlyingAlgebra B)_0^2})
A = aInfAlg(E,LengthLimit=>4)
assert((complex A)_4 == 0 and aInfOperation(A,{2,2}) == 0)
///

TEST ///
-- Odd products anticommute and the complete bounded algebra has zero
-- pieces above the ambient exterior bound, independently of a cutoff.
Q = QQ[x,y]
D = koszulComplexDGA ideal(x,y)
A = aInfAlg D
C = complex A
E = C_1
f = aInfOperation(A,{1,1})
assert(C.dd_1 == vars Q and C.dd_2 == polyDifferential(2,D))
assert(f*(E_0 ** E_1) != 0 and f*(E_0 ** E_1) == -f*(E_1 ** E_0))
assert(aInfOperation(A,{1,2}) == 0 and aInfOperation(A,{1,1,1}) == 0)
assert(checkStasheff A and A == aInfAlg(D,LengthLimit=>8))
assert(aInfOperation(A,{0}) == 0 and aInfOperation(A,{0,0}) == id_(Q^1))
assert(try(aInfOperation(A,{});false) else true)
assert(try(aInfOperation(A,{-1});false) else true)
Z = aInfAlg freeDGAlgebra(Q,{})
assert(concentration complex Z === (0,0) and (complex Z)_0 == Q^1)
///

TEST ///
-- A binomial relation and its multiples must descend through both maps.
Q = QQ[x,y]
D = freeDGAlgebra(Q,{{1,1},{2,2},{2,2}})
U = underlyingAlgebra D
D = setDiff(D,{sub(x,U),0_U,0_U},InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
B = D/dgIdeal(D,{sub(x,U)*U_1-sub(y,U)*U_2})
A = aInfAlg(B,LengthLimit=>4)
C = complex A
E = C_1
V = C_2
assert(x*V_0 == y*V_1 and y*V_1 != 0)
et = aInfOperation(A,{1,2}) * (E_0 ** V_0)
assert(C.dd_3*et == y*V_1 and isWellDefined C.dd_3)
assert(isWellDefined aInfOperation(A,{2,2}) and checkStasheff A)
///

TEST ///
-- A closed generator of degree zero is a scalar, including its relations.
Q = QQ[x]
D = freeDGAlgebra(Q,{{0,1},{1,1}},Variable=>{v,e})
U = underlyingAlgebra D
D = setDiff(D,{0_U,U_0},InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
B = D/dgIdeal(D,{U_0^2})
A = aInfAlg B
C = complex A
R = ring C
assert(R_0 != 0 and R_0^2 == 0 and C.dd_1*(C_1)_0 == R_0*(C_0)_0)
assert(aInfAlg(A,LengthLimit=>0) == aInfAlg(B,LengthLimit=>0))
///

TEST ///
-- The same accessor must still recover genuine higher products on a
-- non-strict algebra. Avramov's example has a nonzero ternary operation.
Q = QQ[x,y,z,w]
R = Q/ideal(x^2,x*y,y*z,z*w,w^2)
A = aInfAlg sAInfAlgModel R
C = complex A
E = C_1
h = aInfOperation(A,{1,1,1}) * (E_0 ** E_2 ** E_4)
assert(h != 0 and C.dd_4*h != 0)
partial = aInfAlg sAInfAlgModel(R,TensorOrder=>2)
assert(try(aInfOperation(partial,{1,1,1});false) else true)
///
