TEST ///
S = QQ[x,y]
D = taylorComplexDGA {x^2,x*y,y^2}
A = aInfAlg D
C = complex A
assert(C == toComplex D and checkStasheff A)
assert(entries aInfOperation(A,{1,1}) == {{0_S,x,0_S,-x,0_S,0_S,0_S,0_S,0_S},
    {0_S,0_S,1_S,0_S,0_S,0_S,-1_S,0_S,0_S},{0_S,0_S,0_S,0_S,0_S,y,0_S,-y,0_S}})
assert(aInfOperation(A,{1,1,1}) == 0)
E = minimizingEquivalence A
assert(isWellDefined E and isNormalizedContraction E)
assert(E#"sourceThrough" === infinity and E#"targetThrough" === infinity)
assert(apply(4,j -> rank (target E)_j) == {1,3,2,0})
assert(all(values checkHomotopyEquivalence(E,3),v -> v === true))
h = E#"h"
assert(h_2*C.dd_3 == id_(C_3))
B = aInfAlg(D,LengthLimit=>2)
E2 = minimizingEquivalence B
assert(E2#"sourceThrough" == 2 and E2#"targetThrough" == 2 and isWellDefined E2)
assert(all(values checkHomotopyEquivalence(E2,1),v -> v === true))
assert(instance((checkHomotopyEquivalence(E2,2))#"sourceHomotopy",String))
assert(aInfAlg(D,LengthLimit=>4) == A)
///

TEST ///
-- The Taylor resolution of Avramov's ring is one term longer than the
-- minimal resolution. Its top face gives a degree-zero dual generator
-- that cancels on minimization.
S = QQ[x,y,z,w]
forms = {x^2,x*y,y*z,z*w,w^2}
C = complex aInfAlg taylorComplexDGA forms
R = S/ideal forms; P = aInfinity R; M = R^1
G = sAInfModModel(sAInfAlg P,M,C,Check=>true)
T = merge(G#"mm",hashTable{"module"=>M,"resolution"=>C},plus)
D = dualAInfinityStructure(P,T)
H = sAInfMod(D#"algebra",D); E = minimizingEquivalence H
N = homotopyTransfer E; X = aInfMod N; V = complex X
assert(isWellDefined G and isWellDefined H and isNormalizedContraction E)
assert(isWellDefined N and isWellDefined X and checkStasheff(X,3))
assert(apply(6,j->rank (source E)_j) == {1,5,10,10,5,1})
assert(apply(6,j->rank V_j) == {0,1,4,7,5,1})
assert(all(0..5,j->all(values checkHomotopyEquivalence(E,j),s->s===true)))
assert(all(0..5,j->isIsomorphism(HH_j(E#"p"))))
e = (complex(X#"algebra"))_1; v = (V_1)_0; n = aInfOperation X
assert(n_3(e_2,e_4,v) == -(V_4)_0 and n_3(e_4,e_2,v) == (V_4)_0)
-- Reversing a resolution of length p puts the dual of C_i in degree
-- p-i. Shifting by -(dim S-p) gives the common normalized degree dim S-i.
Dmin = dualAInfinityStructure P
assert(D#"normalizationShift" == -1 and Dmin#"normalizationShift" == 0)
Z = X[-D#"normalizationShift"]
Zmin = aInfMod sAInfMod(Dmin#"algebra",Dmin)
K = complex Z; L = complex Zmin
assert(isWellDefined Z and isWellDefined Zmin and concentration K === (0,4))
assert(betti K == betti L and all(0..4,j->prune HH_j K == prune HH_j L))
///
