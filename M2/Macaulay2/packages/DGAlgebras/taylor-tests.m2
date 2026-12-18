TEST ///
S = QQ[x,y,Degrees=>{{1,0},{0,1}}]
D = TaylorComplexDGA {x^2,x*y,y^2}
U = underlyingAlgebra D
C = toComplex D
assert(class D === DGAlgebra and isWellDefined D and isHomogeneous D)
assert(maxDegree D == 3 and apply(4,j -> rank C_j) == {1,3,3,1})
assert(generatorDegrees D / first == {1,1,1,2,2,3})
assert(degrees C_2 == {{2,1},{2,2},{1,2}})
assert(C.dd_1 == matrix{{x^2,x*y,y^2}})
assert(entries C.dd_2 == {{-y,-y^2,0_S},{x,0_S,-y},{0_S,x^2,x}})
assert(entries C.dd_3 == {{y},{-1_S},{x}})
assert(C.dd^2 == 0 and all({1,2,3},j -> HH_j C == 0) and ann HH_0 C == ideal(x^2,x*y,y^2))
assert(dgComplex D == C and isAcyclic D)
v = flatten entries getBasis(1,D)
b = flatten entries getBasis(2,D)
topFace = first flatten entries getBasis(3,D)
assert(v#0*v#1 == sub(x,U)*b#0 and v#0*v#2 == b#1 and v#1*v#2 == sub(y,U)*b#2)
assert(v#1*v#0 == -v#0*v#1 and b#0*b#0 == 0 and b#0*v#1 == 0)
assert(b#0*v#2 == sub(y,U)*topFace and v#0*b#2 == sub(x,U)*topFace)
assert(diff(D,topFace) == sub(y,U)*b#0-b#1+sub(x,U)*b#2)
scan(flatten apply(4,j -> flatten entries getBasis(j,D)),a ->
    scan(flatten apply(4,j -> flatten entries getBasis(j,D)),b ->
        assert(diff(D,a*b) == diff(D,a)*b+(-1)^(first degree a)*a*diff(D,b))))
///

TEST ///
-- The components of the full face interleave; its canonical product
-- picks up the permutation sign. In characteristic two that sign disappears.
scan({QQ,ZZ/2},k -> (
    S := k[x,y,z]; D := taylorComplexDGA(S,{x^2,y,x*z},Variable=>"u");
    U := underlyingAlgebra D; E := flatten entries getBasis(1,D);
    P := flatten entries getBasis(2,D); T := first flatten entries getBasis(3,D);
    assert(generatorDegrees D / first == {1,1,1,2});
    assert(E#0*E#2 == sub(x,U)*P#1 and P#1*E#1 == -T and T != 0);
    assert(E#0*E#1*E#2 == sub(x,U)*T);
    assert(diff(D,T) == sub(x,U)*P#2-sub(y,U)*P#1+sub(z,U)*P#0);
    C := toComplex D;
    assert(isWellDefined D and C.dd^2 == 0);
    assert(toComplexMap identityDGAlgebraMap D == id_C);
    assert(getBoundaryPreimage(D,diff(D,T)) == (true,T));
    unitAction := dgAlgebraMultMap(D,1_U);
    assert(all(0..3,i -> unitAction_i == id_(C_i)));
    M := freeDGModule(D,{{0,0}});
    g := identityDGModuleMap M; B := toComplex M;
    assert(all(0..3,i -> toComplexMap(g,i) == id_(B_i)) and entries B.dd_3 == entries C.dd_3)))
///

TEST ///
S = QQ[x,y,z]
L = {x^2,y^3,z}
D = taylorComplexDGA L
K = koszulComplexDGA L
assert(generatorDegrees D == generatorDegrees K and maxDegree D == 3)
assert(toComplex D == toComplex K)
assert(all(0..3,j -> numcols getBasis(j,D,Limit=>1) == 1))
Z = taylorComplexDGA(S,{})
assert(maxDegree Z == 0 and concentration toComplex Z === (0,0) and (toComplex Z)_0 == S^1)
assert(maxDegree taylorComplexDGA ideal(0_S) == 0)
D = taylorComplexDGA {2*x,x}
assert(entries (toComplex D).dd_1 == {{2*x,x}} and entries (toComplex D).dd_2 == {{-1_S},{2_S}})
D = taylorComplexDGA {1_S,x}
assert(coker (toComplex D).dd_1 == 0 and HH_1 toComplex D == 0)
assert(maxDegree taylorComplexDGA monomialIdeal(x,x*y) == 1)
assert(maxDegree taylorComplexDGA ideal(x,x*y) == 2)
assert(try(taylorComplexDGA {x+y};false) else true)
assert(try(taylorComplexDGA {0_S};false) else true)
///

TEST ///
S = QQ[x,y]
D = taylorComplexDGA {x^2,x*y,y^2}
Snew = QQ[z]
phi = map(Snew,S,{z,z})
B = baseChange(D,phi)
assert(all({1,2,3},i -> entries (dgComplex B).dd_i == entries phi ((dgComplex D).dd_i)))
K = B ** QQ
C = dgComplex K
assert(K === B ** QQ and maxDegree K == 3 and zerothHomology K === QQ)
assert(apply(4,i -> rank C_i) == {1,3,3,1} and entries C.dd_3 == {{0_QQ},{-1_QQ},{0_QQ}})
v = flatten entries getBasis(1,K)
b = flatten entries getBasis(2,K)
assert(v#0*v#1 == 0 and v#0*v#2 == b#1 and b#1 != 0 and b#0*b#0 == 0)
assert(try(adjoinVariables(D,{first gens underlyingAlgebra D});false) else true)
assert(try(subDGAlgebra(D,{0,1});false) else true)
assert(try(D ** D;false) else true)
U = underlyingAlgebra D
zeroes = toList(numgens U:0_U)
old = D ** QQ
setDiff(D,zeroes,InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
assert(isWellDefinedDifferential D and all({1,2,3},i -> (dgComplex (D ** QQ)).dd_i == 0))
-- Killing the edge 01 breaks the relation e_0 e_1 = x e_01 even with zero differential.
assert(not isWellDefined dgAlgebraMap(D,D,matrix {apply(numgens U,j -> if j == 3 then 0_U else U_j)}))
assert(old =!= D ** QQ and (dgComplex old).dd_3 != 0)
setDiff(K,toList(numgens underlyingAlgebra K:0_(underlyingAlgebra K)))
assert(zerothHomology K === QQ and (dgComplex K).dd_3 == 0)
fiber = baseChange(taylorComplexDGA {S_0},map(QQ,S,{1_QQ,0_QQ}))
assert(coker (dgComplex fiber).dd_1 == 0 and 1_(zerothHomology fiber) == 0)
-- All generator images square to zero, but d(e_0 e_01) = e_01.
setDiff(D,{1_U} | drop(zeroes,1),InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
assert(not isWellDefinedDifferential D and not isWellDefined D)
-- The edge maps to x times a Koszul product. Both its relation and its
-- differential must hold after applying the map.
D2 = taylorComplexDGA {x^2,x*y}
K2 = koszulComplexDGA {x,y}
V2 = underlyingAlgebra K2
xx = sub(x,V2)
f2 = dgAlgebraMap(K2,D2,matrix {{xx*V2_0,xx*V2_1,xx*V2_0*V2_1}})
assert(isWellDefined f2 and isComplexMorphism toComplexMap f2)
///

TEST ///
-- The four-cycle has disjoint edges whose product reaches degree four.
-- Check every product in the actual quotient in the oriented face basis.
S = QQ[w,x,y,z]
L = {w*x,x*y,y*z,z*w}
D = taylorComplexDGA L
U = underlyingAlgebra D
C = toComplex D
assert(apply(5,j -> rank C_j) == {1,4,6,4,1})
assert(all(1..4,j -> HH_j C == 0) and ann HH_0 C == ideal L)
faceList = flatten apply(5,j -> sort subsets(4,j))
faceElements = hashTable apply(faceList,flatten apply(5,j -> flatten entries getBasis(j,D)),(F,e) -> F=>e)
faceLabels = hashTable apply(faceList,F -> F => if #F == 0 then 1_S else lcm apply(F,i -> L#i))
scan(faceList,F -> scan(faceList,G -> (
    H := sort unique(F|G);
    if #H < #F+#G then assert(faceElements#F*faceElements#G == 0)
    else (
        inversions := #select(F**G,p -> p#0 > p#1);
        coeff := (-1)^inversions * gcd(faceLabels#F,faceLabels#G);
        assert(faceElements#F*faceElements#G == sub(coeff,U)*faceElements#H)))))
///
