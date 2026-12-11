if DGAlgebras.Dictionary#?"taylorComplexDGA" then TEST ///
-- The Taylor algebra of Avramov's ideal is also a free DG module on
-- one generator. Minimizing both sides recovers the regular module
-- over the minimized algebra. Its two ternary trees have different
-- nonzero columns, so this example detects either missing homotopy.
Q = QQ[x,y,z,w]; D = taylorComplexDGA {x^2,x*y,y*z,z*w,w^2}
A = aInfAlg D; F = aInfMod(A,freeDGModule(D,{{0,0}}))
EA = minimizingEquivalence A; EM = minimizingEquivalence F
(B,N) = homotopyTransfer(EA,EM)
C = complex B; V = complex N
assert(isNormalizedContraction EA and isNormalizedContraction EM)
assert(C == target EA and V == target EM and N#"algebra" === B)
assert(apply(5,j -> rank C_j) == {1,5,7,4,1} and C == V)
assert(isWellDefined B and isWellDefined N and checkStasheff(B,3) and checkStasheff(N,3))
assert(B == homotopyTransfer EA and N == aInfMod B)
iA = EA#"i"; hA = EA#"h"; iM = EM#"i"; pM = EM#"p"; hM = EM#"h"
scan(0..4,r -> scan(0..4-r,s -> (
    assert(aInfOperation(N,{r,s}) == pM_(r+s)*aInfOperation(F,{r,s})*(iA_r**iM_s)))))
-- All three inputs have degree one, so both tree signs are positive.
-- The first tree multiplies the two algebra inputs before acting.
leftTree = pM_4*aInfOperation(F,{3,1})*((hA_2*aInfOperation(A,{1,1})*(iA_1**iA_1))**iM_1)
rightTree = pM_4*aInfOperation(F,{1,3})*(iA_1**(hM_2*aInfOperation(F,{1,1})*(iA_1**iM_1)))
ter = aInfOperation(N,{1,1,1})
assert(ter == leftTree+rightTree and ter == aInfOperation(B,{1,1,1}))
fixed = homotopyTransfer EM
assert(aInfOperation(fixed,{1,1,1})*(iA_1**iA_1**id_(V_1)) == rightTree)
U = C_1; W = V_1; n = aInfOperation N
assert(n_3(U_2,U_4,W_0) == (V_4)_0 and rightTree*(U_2**U_4**W_0) == 0)
assert(n_3(U_0,U_2,W_4) == -(V_4)_0 and leftTree*(U_0**U_2**W_4) == 0)
badOps = hashTable apply(pairs N#"mm",(k,f) -> k => if k === {1,1,1} then rightTree else f)
bad = aInfMod(B,V,badOps)
assert(not checkStasheff(bad,3) and not isWellDefined bad)
-- The module itself is unshifted in the suspended-algebra convention.
(Bs,Ns) = homotopyTransfer(minimizingEquivalence(sAInfAlg A),minimizingEquivalence(sAInfMod F))
assert(class Bs === SAInfAlg and class Ns === SAInfMod and Ns#"algebra" === Bs)
assert(aInfAlg Bs == B and aInfMod Ns == N and isWellDefined Ns)
-- Both sources now have a nonzero ternary operation. Transferring
-- their already minimal models again preserves those operations.
(B1,N1) = homotopyTransfer(minimizingEquivalence B,minimizingEquivalence N)
assert(B1 == B and N1 == N and N1#"algebra" === B1)
///

if DGAlgebras.Dictionary#?"taylorComplexDGA" then TEST ///
-- A two-generator DG module on u,v with d(v)=(y*e0-x*e1)u.
-- The attaching coefficient is a cycle since d(e0)=x^2 and d(e1)=xy.
-- The earlier regular-module comparison does not identify this module.
Q = QQ[x,y,z,w]; D = taylorComplexDGA {x^2,x*y,y*z,z*w,w^2}
U = underlyingAlgebra D; A = aInfAlg D
coef = sub(y,U)*U_0-sub(x,U)*U_1
assert(coef != 0 and diff(D,coef) == 0)
M = freeDGModule(D,{{0,0},{2,3}}); W = M.natural
M = setDiff(M,{0,coef*W_0}); F = aInfMod(A,M)
EA = minimizingEquivalence A; EM = minimizingEquivalence F
(B,N) = homotopyTransfer(EA,EM)
C = complex B; V = complex N
assert(N#"algebra" === B and isWellDefined N and checkStasheff N)
assert(apply(7,j -> rank V_j) == {1,5,8,9,8,4,1})
iA = EA#"i"; iM = EM#"i"; hA = EA#"h"; hM = EM#"h"; pM = EM#"p"
leftTree = pM_6*aInfOperation(F,{3,3})*((hA_2*aInfOperation(A,{1,1})*(iA_1**iA_1))**iM_3)
rightTree = pM_6*aInfOperation(F,{1,5})*(iA_1**(hM_4*aInfOperation(F,{1,3})*(iA_1**iM_3)))
assert(leftTree != 0 and rightTree != 0)
assert(aInfOperation(N,{1,1,3}) == leftTree+rightTree and leftTree+rightTree != 0)
///

if DGAlgebras.Dictionary#?"taylorComplexDGA" then TEST ///
-- On D u + D v with d(v)=wu, both ternary trees contribute on the
-- same input. The expected value is twice a generator in degree five.
S = QQ[x,y,z,w]; D = taylorComplexDGA {x^2,x*y,y*z,z*w,w^2}
U = underlyingAlgebra D; M = freeDGModule(D,{{0,0},{1,1}})
G = underlyingAlgebra M; M = setDiff(M,{0,sub(w,U)*G_0})
A = aInfAlg D; F = aInfMod(A,M)
EA = minimizingEquivalence A; EM = minimizingEquivalence F
(B,N) = homotopyTransfer(EA,EM)
C = complex B; V = complex N; E = C_1
assert(isNormalizedContraction EA and isNormalizedContraction EM)
assert(isWellDefined B and isWellDefined N and checkStasheff(N,3))
assert(N#"algebra" === B and C == target EA and V == target EM)
assert(apply(toList(0..max C),j -> rank C_j) == {1,5,7,4,1})
assert(apply(toList(0..max V),j -> rank V_j) == {1,6,12,11,5,1})
a = E_0+E_2; b = E_4; vbar = (V_1)_5; n = aInfOperation N; c = n_2(a,vbar)
assert(V.dd_1*vbar == w*(V_0)_0 and c == (V_2)_7+(V_2)_9)
iA = EA#"i"; hA = EA#"h"; iM = EM#"i"; hM = EM#"h"; pM = EM#"p"
ia = iA_1*a; ib = iA_1*b; ic = iM_2*c
prod = aInfOperation A; act = aInfOperation F
algEdge = hA_2*prod_2(ia,ib); modEdge = hM_3*act_2(ib,ic)
leftTree = act_2(algEdge,ic); rightTree = act_2(ia,modEdge)
-- The face basis of M_j lists the u-summand, then the v-summand.
levels = D#"TaylorFaces"; AC = source EA; MC = source EM
faceIndex = J -> position(levels#(#J),T -> T === J)
algFace = J -> (AC_(#J))_(faceIndex J)
vFace = J -> (MC_(#J+1))_(#(levels#(#J+1))+faceIndex J)
assert(algEdge == -algFace {2,3,4} and modEdge == vFace {2,3,4})
assert(leftTree == vFace {0,2,3,4} and rightTree == leftTree)
g = (V_5)_0
assert(pM_5*leftTree == g and pM_5*rightTree == g and n_3(a,b,c) == 2*g)
assert(aInfOperation(N,{1,1,2})*(a**b**c) == n_3(a,b,c))
(B1,N5) = homotopyTransfer(EA,EM,LengthLimit=>{1,5})
C1 = complex B1; V5 = complex N5; E1 = C1_1; n = aInfOperation N5
a = E1_0+E1_2; b = E1_4; c = n_2(a,(V5_1)_5)
assert(isWellDefined B1 and isWellDefined N5 and checkStasheff(N5,3))
assert(max C1 == 1 and max V5 == 5 and n_3(a,b,c) == 2*(V5_5)_0)
assert(try(aInfOperation(B1,{1,1}); false) else true)
///
