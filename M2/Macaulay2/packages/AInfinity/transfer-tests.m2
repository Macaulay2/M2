TEST ///
-- A tiny associative algebra with two contractible pairs. The only
-- surviving four-input tree is the left comb through u and v:
-- aa=x=d(u), ua=y=d(v), va=z. All other positive products vanish.
Q = QQ[w]
F = Q^1
C = complex(toList(6:F),Base=>1)
ops = hashTable{{3}=>id_F,{5}=>id_F,
    {1,1}=>map(F,F**F,1),{3,1}=>map(F,F**F,1),{5,1}=>map(F,F**F,1)}
A = aInfAlg(Q,C,ops,map(Q^1,F,0))
assert(checkStasheff A)
E = minimizingEquivalence A
B = homotopyTransfer E
V = target E
assert(isNormalizedContraction E and class B === AInfAlg and complex B == V)
assert(apply(7,j -> rank V_j) == {1,1,0,0,0,0,1})
assert(isWellDefined B and checkStasheff B and checkStasheff(sAInfAlg B))
assert(aInfOperation(B,{1,1}) == 0 and aInfOperation(B,{1,1,1}) == 0)
a = (V_1)_0
assert(aInfOperation(B,{1,1,1,1})*(a**a**a**a) == -(V_6)_0)
assert(aInfOperation(B,{1,0,1,1}) == 0)
assert(aInfOperation(B,{0,6})*((V_0)_0 ** (V_6)_0) == (V_6)_0)
-- Transfer of the resulting minimal algebra must also include the
-- one-vertex quaternary tree already present in the source.
assert(homotopyTransfer(minimizingEquivalence B) == B)
-- Adding m3(u,a,a)=z supplies another four-input tree with a ternary
-- root. Its single internal edge distinguishes it from the binary comb.
mixedOps = merge(ops,hashTable{{3,1,1}=>map(F,F**F**F,1)},plus)
mixed = aInfAlg(Q,C,mixedOps,map(F,F,0))
assert(checkStasheff mixed)
mixedResult = homotopyTransfer(minimizingEquivalence mixed)
assert(checkStasheff mixedResult and isWellDefined mixedResult)
assert(aInfOperation(mixedResult,{1,1,1,1})*(a**a**a**a) == -2*(V_6)_0)
-- The fourth product lies at the genuine top degree. It becomes
-- unavailable when either its input arity or its output degree is cut.
order3 = homotopyTransfer(E,TensorOrder=>3)
assert(checkStasheff order3 and aInfOperation(order3,{1,1,1}) == 0)
assert(try(aInfOperation(order3,{1,1,1,1});false) else true)
short = homotopyTransfer(E,LengthLimit=>5)
assert(checkStasheff short and (complex short)_6 == 0)
assert(try(aInfOperation(short,{1,1,1,1});false) else true)
sourceCut = aInfAlg(A,LengthLimit=>5)
fromCut = homotopyTransfer(minimizingEquivalence sourceCut)
assert(checkStasheff fromCut and (complex fromCut)_6 == 0)
assert(try(aInfOperation(fromCut,{1,1,1,1});false) else true)
assert(try(homotopyTransfer(E,TensorOrder=>0);false) else true)
assert(try(homotopyTransfer(E,LengthLimit=>-1);false) else true)
orderCut = aInfAlg(A,TensorOrder=>3)
fromOrderCut = homotopyTransfer(minimizingEquivalence orderCut)
assert(checkStasheff fromOrderCut and isWellDefined fromOrderCut)
assert(try(aInfOperation(fromOrderCut,{1,1,1,1});false) else true)
-- Shifting the source changes the signs of both d and its homotopy.
shifted = homotopyTransfer(minimizingEquivalence(sAInfAlg A))
assert(class shifted === SAInfAlg and isWellDefined shifted and checkStasheff shifted)
assert(aInfAlg shifted == B)
-- For an even left input the other binary tree carries a minus sign.
-- Here a*a=x=d(u), b is even and b*u=z. The transfer has m3(b,a,a)=-z.
G = Q^2
C = complex({F,G,F,Q^0,F},Base=>1)
ops = hashTable{{3}=>map(G,F,{{0_Q},{1_Q}}),
    {1,1}=>map(G,F**F,{{0_Q},{1_Q}}),{2,3}=>map(F,G**F,{{1_Q,0_Q}})}
A = aInfAlg(Q,C,ops,map(F,F,0))
assert(isWellDefined A and checkStasheff A)
E = minimizingEquivalence A
B = homotopyTransfer E
V = target E
assert(isWellDefined B and checkStasheff B)
assert(aInfOperation(B,{2,1,1})*((V_2)_0 ** (V_1)_0 ** (V_1)_0) == -(V_5)_0)
-- In the same degrees, give the even input an original ternary
-- product of 3z. The ternary corolla and the right binary tree both
-- survive projection, giving m3(b,a,a) = 3z - z = 2z.
more = merge(ops,hashTable{{2,1,1}=>map(F,G**F**F,{{3_Q,0_Q}})},plus)
C3 = aInfAlg(Q,C,more,map(F,F,0))
assert(isWellDefined C3)
E3 = minimizingEquivalence C3
B3 = homotopyTransfer E3
assert(isWellDefined B3 and checkStasheff(B3,3))
V = complex B3
a = (V_1)_0
b = (V_2)_0
i = E3#"i"
p = E3#"p"
h = E3#"h"
srcOps = aInfOperation C3
ia = i_1*a
ib = i_2*b
corolla = p_5*srcOps_3(ib,ia,ia)
rightTree = -p_5*srcOps_2(ib,h_2*srcOps_2(ia,ia))
z = (V_5)_0
assert(corolla == 3*z and rightTree == -z)
m = aInfOperation B3
assert(m_3(b,a,a) == corolla+rightTree)
///

TEST ///
-- An equivalence need not be normalized: one can change the target
-- homotopy k by a cycle without changing any source-side transfer tree.
Q = QQ[w]
F = Q^1
A = aInfAlg(Q,complex({F,F},Base=>1),hashTable{},map(F,F,0))
C = complex A
z = map(C,C,0,Degree=>1)
k = map(C,C,hashTable{1=>id_F},Degree=>1)
E = homotopyEquivalence(A,C,{id_C,id_C},{z,k})
assert(isWellDefined E and not isNormalizedContraction E)
B = homotopyTransfer E
assert(isWellDefined B and checkStasheff B and B == A)
-- Using k instead as the source homotopy produces a nonzero unit
-- tree on (1,1,v), although the binary product remains unital.
badHigherUnit = homotopyEquivalence(A,C,{id_C,id_C},{k,z})
assert(isWellDefined badHigherUnit and try(homotopyTransfer badHigherUnit;false) else true)
-- A scalar change of basis can be a chain equivalence while moving the unit.
scale = 2*id_C
badUnit = homotopyEquivalence(A,C,{scale,(1/2)*id_C},{z,z})
assert(isWellDefined badUnit and try(homotopyTransfer badUnit;false) else true)
-- A target disk in degrees 1,2 has homotopic identities via k. The
-- induced binary product with 1 on that disk is zero.
R = aInfAlg Q
V = complex {map(F,F,0),id_F}
p = map(V,complex R,hashTable{0=>id_F})
i = map(complex R,V,hashTable{0=>id_F})
h = map(complex R,complex R,0,Degree=>1)
k = map(V,V,hashTable{1=>id_F},Degree=>1)
unitalFailure = homotopyEquivalence(R,V,{p,i},{h,k})
assert(isWellDefined unitalFailure and try(homotopyTransfer unitalFailure;false) else true)
justUnit = homotopyTransfer(minimizingEquivalence R)
assert(complex justUnit == complex R and checkStasheff justUnit and isWellDefined justUnit)
contractible = aInfAlg(Q,complex(F,Base=>1),hashTable{},id_F)
lostUnit = minimizingEquivalence contractible
assert(target lostUnit == 0 and try(homotopyTransfer lostUnit;false) else true)
-- Source and target have the right shapes, but sending 1 mod w to 1
-- fails to define a Q-linear map. The algebra checker must test descent.
M = coker matrix{{w}}
badMap = aInfAlg(Q,complex(M,Base=>1),hashTable{},map(F,M,{{1_Q}}))
assert(not isWellDefined badMap and not isWellDefined(sAInfAlg badMap))
badChain = aInfAlg(Q,complex(toList(5:F),Base=>1),hashTable{{4}=>id_F,{5}=>id_F},map(F,F,0))
badChain.cache#"AInfinityCheckLimit" = 1
assert(not checkStasheff(badChain,1) and not isWellDefined badChain)
torsion = aInfAlg(Q,complex({M,M},Base=>1),hashTable{{1,1}=>map(M,M**M,{{1_Q}})},map(F,M,0))
C = complex torsion
z = map(C,C,0,Degree=>1)
unchanged = homotopyTransfer homotopyEquivalence(torsion,C,{id_C,id_C},{z,z})
assert(isWellDefined unchanged and unchanged == torsion and aInfOperation(unchanged,{1,1}) != 0)
///

TEST ///
-- A real DGAlgebras snapshot with an internal zero differential. The
-- surviving d4 still enters the Leibniz identity with inputs (3,1).
Q = QQ[x,y]
D = minimalModel(ideal(x^2,x*y),EndDegree=>2)
A = aInfAlg(D,LengthLimit=>4)
E = minimizingEquivalence A
B = homotopyTransfer E
V = target E
assert(complex B == V and V.dd_3 == 0 and V.dd_4 != 0 and aInfOperation(B,{4}) == V.dd_4)
assert(isWellDefined B and checkStasheff B and checkStasheff(B,2))
assert(B.cache#"AInfinityResolutionThrough" == 4 and B.cache#"AInfinityCheckLimit" == 3)
assert(try(aInfOperation(B,{1,2,2});false) else true)
///

TEST ///
-- Two nontrivial branches meet at a binary root: aa=d(u) and uu=z.
-- There is a single balanced tree contributing to the fourth product.
Q = QQ[x]
F = Q^1
mu = map(F,F**F,1)
A = aInfAlg(Q,complex(toList(6:F),Base=>1),
    hashTable{{3}=>id_F,{1,1}=>mu,{3,3}=>mu},map(F,F,0))
B = homotopyTransfer minimizingEquivalence A
assert(isWellDefined B and checkStasheff B and entries aInfOperation(B,toList(4:1)) == {{-1_Q}})
-- Three successive disk contractions give a fifth product on a degree-one input.
ops = hashTable((for j in {3,5,7} list {j}=>id_F) | (for j in {1,3,5,7} list {j,1}=>mu))
A = aInfAlg(Q,complex(toList(8:F),Base=>1),ops,map(F,F,0))
B = homotopyTransfer minimizingEquivalence A
assert(isWellDefined B and checkStasheff B and entries aInfOperation(B,toList(5:1)) == {{-1_Q}})
///

if DGAlgebras.Dictionary#?"taylorComplexDGA" then TEST ///
-- Compare all binary blocks, including scalar action, with the projected
-- Taylor product. The minimal target and the Taylor input have different
-- top degrees in several of these examples.
transferTaylor = (L,expected) -> (
    A := aInfAlg taylorComplexDGA L;
    E := minimizingEquivalence A;
    B := homotopyTransfer E;
    V := target E; p := E#"p"; i := E#"i";
    assert(class B === AInfAlg and complex B == V);
    assert(apply(#expected,j -> rank V_j) == expected);
    assert(isNormalizedContraction E and isWellDefined V and isWellDefined B and checkStasheff B);
    scan(0..max V,r -> scan(0..max V,s -> (
        f := aInfOperation(B,{r,s});
        assert(isWellDefined f and f == p_(r+s)*aInfOperation(A,{r,s})*(i_r ** i_s)))));
    B)
Q = QQ[x,y,z,w]
transferTaylor({x^2,x*y,y^2},{1,3,2,0})
transferTaylor({x^2,y^3,z^2},{1,3,3,1})
transferTaylor({x^2,x*y},{1,2,1})
transferTaylor({x*y,y*z,z*w,w*x},{1,4,4,1,0})
transferTaylor({x,x,x*y},{1,1,0,0})
B = transferTaylor({x^2,x*y,y*z,z*w,w^2},{1,5,7,4,1,0})
V = complex B
g = aInfOperation(B,{1,1})
ternary = aInfOperation(B,{1,1,1})
-- Each degree-one differential is scalar, so strict unitality kills
-- every m3 term involving a differentiated input.
associator = aInfOperation(B,{1,2})*(id_(V_1)**g) - aInfOperation(B,{2,1})*(g**id_(V_1))
assert(associator != 0 and V.dd_4*ternary == associator)
-- In the minimizing basis d4 is injective. This bracketing difference
-- is -d4 on the unique generator of V4 and determines m3 on this tensor.
v = V_1
assert(ternary*(v_0**v_2**v_4) == -(V_4)_0)
assert(checkStasheff(B,3) and checkStasheff(sAInfAlg B))
without3 = hashTable select(pairs B#"mm",(k,f) -> #k != 3)
bad = aInfAlg(Q,B#"natural",without3,B#"d")
assert(not checkStasheff(bad,3) and not checkStasheff bad and not isWellDefined bad)
assert(try(homotopyTransfer(minimizingEquivalence bad);false) else true)
Q = (ZZ/2)[x,y,z,w]
transferTaylor({x*y,y*z,z*w,w*x},{1,4,4,1,0})
///
