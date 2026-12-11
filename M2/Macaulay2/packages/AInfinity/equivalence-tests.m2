TEST ///
-- Minimizing the degree-three prefix and restricting a minimization from
-- degree four give different results: d(t^2)=2et accounts for the difference.
Q = QQ[x]
D = freeDGAlgebra(Q,{{1,1},{2,1}},Variable=>{e,t})
U = underlyingAlgebra D
D = setDiff(D,{0_U,U_0},InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
A = aInfAlg(D,LengthLimit=>4)
E = minimizingEquivalence A
C = source E
V = target E
assert(class E === HomotopyEquivalence and E#"structure" === A)
assert(isWellDefined E and isNormalizedContraction E)
assert(apply(5,j->rank V_j) == {1,0,0,0,0})
h = E#"h"
assert(h_1*(C_1)_0 == (C_2)_0 and 2*h_3*(C_3)_0 == (C_4)_0)
A3 = aInfAlg(D,LengthLimit=>3)
E3 = minimizingEquivalence A3
assert(rank (target E3)_3 == 1 and isNormalizedContraction E3)
p = naiveTruncation(E#"p",(0,3))
i = naiveTruncation(E#"i",(0,3))
h = naiveTruncation(h,(0,3))
k = naiveTruncation(E#"k",(0,3))
V = target p
cut = homotopyEquivalence(A3,V,{p,i},{h,k},SourceLimit=>infinity)
assert(cut#"sourceThrough" == 3 and isWellDefined cut)
assert(try(homotopyEquivalence(A3,V,{p,i},{h,k},SourceLimit=>4); false) else true)
report = checkHomotopyEquivalence(cut,3)
assert(report#"p" === true and report#"i" === true and report#"targetHomotopy" === true)
assert(instance(report#"sourceHomotopy",String))
assert(all(values checkHomotopyEquivalence(cut,2),v -> v === true))
assert(try(checkHomotopyEquivalence(cut,4); false) else true)
-- Give the same three visible degrees genuine bounded support by taking
-- the square-zero multiplication on their positive part.
unary = hashTable select(pairs A3#"mm",(j,f)->#j == 1)
bounded = aInfAlg(Q,A3#"natural",unary,A3#"d")
assert(checkStasheff bounded)
failTop = homotopyEquivalence(bounded,V,{p,i},{h,k},Check=>false)
assert(not isWellDefined failTop)
assert((checkHomotopyEquivalence(failTop,3))#"sourceHomotopy" == id_((source p)_3))
assert(try(homotopyEquivalence(bounded,V,{p,i},{h,k}); false) else true)
-- A known failure below the cutoff must still invalidate a partial object.
failLow = homotopyEquivalence(A3,V,{p,i},{0*h,k},Check=>false)
assert(not isWellDefined failLow and (checkHomotopyEquivalence(failLow,1))#"sourceHomotopy" == id_((source p)_1))
///

TEST ///
-- The target disk has nonfree terms. Each homotopy inverts its own disk
-- differential; neither composite of the degree-zero maps is the identity.
Q = QQ[x]
F = Q^1
M = coker matrix{{x}}
A = aInfAlg(Q,complex({F,F},Base=>1),hashTable{{2}=>id_F},map(F,F,0))
C = complex A
V = complex {map(F,M,0),id_M}
p = map(V,C,j->if j==0 then id_F else map(V_j,C_j,0))
i = map(C,V,j->if j==0 then id_F else map(C_j,V_j,0))
h = map(C,C,hashTable{1=>id_F},Degree=>1)
k = map(V,V,hashTable{1=>id_M},Degree=>1)
E = homotopyEquivalence(A,V,{p,i},{h,k})
assert(isWellDefined E and not isNormalizedContraction E and ann (target E)_2 == ideal x)
assert(all(values checkHomotopyEquivalence(E,2),v -> v === true))
failK = homotopyEquivalence(A,V,{p,i},{h,0*k},Check=>false)
assert(not isWellDefined failK and (checkHomotopyEquivalence(failK,2))#"targetHomotopy" == id_M)
cut = homotopyEquivalence(A,V,{p,i},{h,k},TargetLimit=>2)
r = checkHomotopyEquivalence(cut,2)
assert(r#"sourceHomotopy" === true and instance(r#"targetHomotopy",String))
-- A representative sending 1 modulo x to 1 in Q does not descend.
bad = map(F,M,{{1_Q}})
assert(not isWellDefined bad)
badI = map(C,V,hashTable{0=>id_F,1=>bad})
assert(try(homotopyEquivalence(A,V,{p,badI},{h,k},Check=>false); false) else true)
assert(try(homotopyEquivalence(A,V,{p},{h,k}); false) else true)
assert(try(homotopyEquivalence(A,V,{p,i},{id_C,k}); false) else true)
assert(try(homotopyEquivalence(A,V,{p,i},{h,k},TargetLimit=>"two"); false) else true)
-- Both chain-map identities use the top differential even at a cutoff.
g = map(C,C,hashTable{2=>id_F})
z = 0*h
failP = homotopyEquivalence(A,C,{g,id_C},{z,z},SourceLimit=>2,TargetLimit=>2,Check=>false)
failI = homotopyEquivalence(A,C,{id_C,g},{z,z},SourceLimit=>2,TargetLimit=>2,Check=>false)
r = checkHomotopyEquivalence(failP,2)
s = checkHomotopyEquivalence(failI,2)
assert(r#"p" == id_F and r#"i" === true and s#"i" == id_F and s#"p" === true)
assert(not isWellDefined failP and not isWellDefined failI)
G = aInfMod(aInfAlg Q,V,hashTable{{2}=>id_M})
assert(try(minimizingEquivalence G; false) else true)
///

TEST ///
-- The square-zero algebra has two contractible disks. A valid homotopy
-- can have nonzero square even when it kills the unit and pi is identity.
Q = QQ[x]
F = Q^1
A = aInfAlg(Q,complex({F,F,F,F},Base=>1),hashTable{{2}=>id_F,{4}=>id_F},map(F,F,0))
C = complex A
V = complex F
p = map(V,C,hashTable{0=>id_F})
i = map(C,V,hashTable{0=>id_F})
h = map(C,C,hashTable{1=>id_F,2=>id_F,3=>id_F},Degree=>1)
k = map(V,V,0,Degree=>1)
E = homotopyEquivalence(A,V,{p,i},{h,k})
assert(isWellDefined E and p*i == id_V and p*h == 0 and h*i == 0)
assert(h_2*h_1 != 0 and not isNormalizedContraction E)
///

TEST ///
-- The cutoff moves with the grading of a shifted source. An empty
-- degree-zero snapshot still knows its unit but not its homotopy there.
Q = QQ[x]
D = freeDGAlgebra(Q,{{2,2}})
A = aInfAlg(D,LengthLimit=>0)
B = sAInfAlg A
scan({A,B,aInfMod A,sAInfMod B},X -> (
    E := minimizingEquivalence X;
    assert(E#"structure" === X and isWellDefined E and isNormalizedContraction E);
    assert(E#"sourceThrough" == E#"targetThrough" and E#"sourceThrough" == max source E);
    r := checkHomotopyEquivalence(E,max source E);
    assert(r#"p" === true and r#"i" === true and instance(r#"sourceHomotopy",String))))
-- A genuinely zero module has trivial equations in every degree.
Z = aInfMod(aInfAlg Q,complex(Q^0,Base=>-2),hashTable{})
E = minimizingEquivalence Z
assert(isNormalizedContraction E and all(values checkHomotopyEquivalence(E,-2),v -> v === true))
///

TEST ///
-- A change of basis mixes the two generators in each end of a disk.
-- The normalized homotopy must contract its kernel in the original bases.
Q = QQ[x]
F = Q^2
d = matrix{{1_Q,1_Q},{1_Q,1_Q}}
A = aInfAlg(Q,complex({F,F},Base=>1),hashTable{{2}=>d},map(Q^1,F,0))
E = minimizingEquivalence A
assert(apply(3,j->rank (target E)_j) == {1,1,1})
assert(isNormalizedContraction E)
-- When an entire complex is contractible, its minimization is zero,
-- even when its homological support lies in negative degrees.
K = aInfAlg(Q,complex(Q^1,Base=>1),hashTable{},id_(Q^1))
E = minimizingEquivalence((aInfMod K)[2])
assert(concentration source E === (-2,-1) and target E == 0)
assert(isNormalizedContraction E and all(values checkHomotopyEquivalence(E,-1),v -> v === true))
///

TEST ///
-- Stabilize the resolution of Avramov's ring by a disk in degrees 2 -> 1.
-- Lift the regular module action on that resolution before taking its dual.
S = QQ[x,y,z,w]
R = S/ideal(x^2,x*y,y*z,z*w,w^2)
P = aInfinity R; M = R^1
C = P#"SResolution" ++ complex({id_(S^{-3})},Base=>1)
G = sAInfModModel(sAInfAlg P,M,C,Check=>true)
assert(isWellDefined G and apply(5,j->rank C_j) == {1,6,8,4,1})
T = merge(G#"mm",hashTable{"module"=>M,"resolution"=>C},plus)
dualTable = dualAInfinityStructure(P,T)
H = sAInfMod(dualTable#"algebra",dualTable); Y = aInfMod H
assert(isWellDefined H and isWellDefined Y)
E = minimizingEquivalence Y; N = homotopyTransfer E
U = source E; V = complex N; p = E#"p"; h = E#"h"
assert(isWellDefined E and isNormalizedContraction E and V == target E)
assert(apply(5,j->rank U_j) == {1,4,8,6,1} and apply(5,j->rank V_j) == {1,4,7,5,1})
-- After reversal the disk lies in degrees 3 -> 2. Its unit pairs the
-- last generator in each of those two degrees.
assert(U.dd_3*(U_3)_5 == (U_2)_7 and h_2*(U_2)_7 == (U_3)_5)
assert(all(0..4,j->all(values checkHomotopyEquivalence(E,j),v->v===true)))
assert(all(0..4,j->isIsomorphism(HH_j p)))
assert(ann HH_0 V == ideal vars S and HH_1 V != 0 and all(2..4,j->prune HH_j V == 0))
assert(N#"algebra" === Y#"algebra" and isWellDefined N and checkStasheff(N,3))
e = (complex(N#"algebra"))_1; v = (V_0)_0; n = aInfOperation N
assert(n_2(e_0,v) == S_0*(V_1)_3)
assert(n_3(e_2,e_4,v) == (V_3)_0 and n_3(e_4,e_2,v) == -(V_3)_0)
-- Transferring the shifted dual first gives the same actions.
Es = minimizingEquivalence H; Ns = homotopyTransfer Es
assert(isNormalizedContraction Es and isWellDefined Ns and aInfMod Ns == N)
///
