TEST ///
-- The pivot is 2 in row 0, column 2 of d3. Its row and column
-- both have other nonzero entries, and d2 and d4 are nonzero.
Q = QQ[x,y]
F = Q^1; F2 = Q^{-1,0,0}; F3 = Q^{-2,-2,-1,-4}; F4 = Q^{-3}
d2 = map(F,F2,{{y,-1,1}})
d3 = map(F2,F3,{{x,0,2,0},{x*y,y^2,-2*y,0},{0,y^2,-4*y,0}})
d4 = map(F3,F4,{{y},{-2*x},{-x*y/2},{0}})
A = aInfAlg(Q,complex({F,F2,F3,F4},Base=>1),hashTable{{2}=>d2,{3}=>d3,{4}=>d4},map(F,F,0))
E = contract(A,2,0,3)
C = source E; V = target E; p = E#"p"; i = E#"i"; h = E#"h"
assert(isWellDefined A and class E === HomotopyEquivalence and E#"structure" === A)
assert(isWellDefined E and isNormalizedContraction E)
assert(all(0..4,n -> all(values checkHomotopyEquivalence(E,n),v -> v === true)))
assert(V_2 == Q^2 and V_3 == Q^{-2,-2,-4} and V_4 == F4)
assert(entries V.dd_2 == {{-1_Q,1_Q}} and entries V.dd_4 == {{y},{-2*x},{0_Q}})
assert(entries V.dd_3 == {{2*x*y,y^2,0_Q},{2*x*y,y^2,0_Q}})
assert(entries p_2 == {{y,1_Q,0_Q},{2*y,0_Q,1_Q}} and entries i_3 == {{1_Q,0_Q,0_Q},{0_Q,1_Q,0_Q},{-x/2,0_Q,0_Q},{0_Q,0_Q,1_Q}})
assert(h_2*(C_2)_0 == (1/2)*(C_3)_2 and p*i == id_V and id_C-i*p == C.dd*h+h*C.dd)
assert(isWellDefined homotopyTransfer E)
assert(try(contract(A,0,0,3);false) else true) -- x is a nonunit
assert(try(contract(A,0,2,3);false) else true) -- the reversed indices select zero
scan({(-1,0,3),(4,0,3),(0,-1,3),(0,3,3),(0,0,5)},(s,t,n) ->
    assert(try(contract(A,s,t,n);false) else true))
-- Suspension negates the differential and the elementary homotopy.
Es = contract(sAInfAlg A,2,0,4)
assert(isNormalizedContraction Es and (Es#"h")_3 == -h_2)
assert(aInfAlg homotopyTransfer Es == homotopyTransfer E)
-- At a cutoff the outgoing top differential still permits cancellation.
cut = contract(aInfAlg(A,LengthLimit=>3),2,0,3)
assert(cut#"sourceThrough" == 3 and cut#"targetThrough" == 3 and isNormalizedContraction cut)
report = checkHomotopyEquivalence(cut,3)
assert(instance(report#"sourceHomotopy",String) and instance(report#"targetHomotopy",String))
assert(isWellDefined homotopyTransfer cut and try(checkHomotopyEquivalence(cut,4);false) else true)
///

TEST ///
-- Degrees 1,...,6 have bases a,x,u,y,v,z. Besides the binary
-- products aa=x, ua=y, va=z, the input already has two ternary products.
Q = QQ[w]; F = Q^1; mu2 = map(F,F**F,1); mu3 = map(F,F**F**F,1)
ops = hashTable{{3}=>id_F,{5}=>id_F,{1,1}=>mu2,{3,1}=>mu2,{5,1}=>mu2,{1,1,1}=>mu3,{3,1,1}=>mu3}
A = aInfAlg(Q,complex(toList(6:F),Base=>1),ops,map(F,F,0))
assert(isWellDefined A and checkStasheff A)
E1 = contract(A,0,0,3); B = homotopyTransfer E1
assert(isNormalizedContraction E1 and isWellDefined B and checkStasheff B)
assert(apply(7,j -> rank (target E1)_j) == {1,1,0,0,1,1,1})
-- m3(a,a,a) was y. Contracting d(u)=x adds ua=y to that operation.
assert(entries aInfOperation(B,toList(3:1)) == {{2_Q}})
assert(entries aInfOperation(B,toList(4:1)) == {{-1_Q}})
E2 = contract(B,0,0,5); Z = homotopyTransfer E2
assert(isNormalizedContraction E2 and isWellDefined Z and checkStasheff Z)
assert(apply(7,j -> rank (target E2)_j) == {1,1,0,0,0,0,1})
-- Contracting d(v)=y now feeds 2v to va=z. The new contribution
-- -2z and the existing quaternary -z give a final coefficient of -3.
assert(aInfOperation(Z,toList(3:1)) == 0 and entries aInfOperation(Z,toList(4:1)) == {{-3_Q}})
-- Compare to the single composite chain contraction independently.
C = complex A; W = target E2
p1 = E1#"p"; i1 = E1#"i"; p2 = E2#"p"; i2 = E2#"i"
H = E1#"h" + i1*(E2#"h")*p1
both = homotopyEquivalence(A,W,{p2*p1,i1*i2},{H,map(W,W,0,Degree=>1)})
assert(isNormalizedContraction both and homotopyTransfer both == Z)
reverseFirst = homotopyTransfer contract(A,0,0,5)
assert(homotopyTransfer contract(reverseFirst,0,0,3) == Z)
///

TEST ///
-- The unit acquires an inverse from the defining relation of Q.
S = QQ[t]; Q = S/ideal(t^2); F = Q^1; u = 1_Q+Q_0
A = aInfAlg(Q,complex({F,F},Base=>1),hashTable{{2}=>map(F,F,u)},map(F,F,0))
E = contract(A,0,0,2)
assert(isNormalizedContraction E and entries (E#"h")_1 == {{1_Q-Q_0}})
assert(isWellDefined homotopyTransfer E)
-- Cancel a unit in the same degree twice. The surviving column 1
-- and row 0 both have index 0 after the first cancellation.
Q = QQ[w]; F = Q^2
A = aInfAlg(Q,complex({F,F},Base=>1),hashTable{{2}=>map(F,F,{{0,1},{2,0}})},map(Q^1,F,0))
B = homotopyTransfer contract(A,0,1,2)
assert(entries (complex B).dd_2 == {{1_Q}})
E = contract(B,0,0,2)
assert(isNormalizedContraction E and isWellDefined homotopyTransfer E and (target E)_2 == 0)
-- A contractible scalar is valid chain data, while the zero target
-- cannot carry the scalar summand required by the unital algebra type.
F = Q^1
A = aInfAlg(Q,complex(F,Base=>1),hashTable{},id_F)
E = contract(A,0,0,1)
assert(target E == 0 and isNormalizedContraction E and try(homotopyTransfer E;false) else true)
-- Only the pivot terms need free bases. A presented module in another
-- degree retains its relations through cancellation and transfer.
M = coker matrix{{w}}
A = aInfAlg(Q,complex({M,F,F},Base=>1),hashTable{{3}=>id_F},map(F,M,0))
E = contract(A,0,0,3)
assert((target E)_1 == M and isNormalizedContraction E and isWellDefined homotopyTransfer E)
A = aInfAlg(Q,complex({M,M},Base=>1),hashTable{{2}=>id_M},map(F,M,0))
assert(try(contract(A,0,0,2);false) else true)
-- Module inputs use their actual displayed degrees, including negative degrees.
G = aInfMod(aInfAlg Q,complex({F,F},Base=>-2),hashTable{{-1}=>id_F})
scan({G,sAInfMod G},X -> (
    E := contract(X,0,0,-1);
    assert(target E == 0 and isNormalizedContraction E)))
///

if DGAlgebras.Dictionary#?"taylorComplexDGA" then TEST ///
-- Cancel all seven scalar pivots in the Taylor complex of Avramov's ideal.
-- Re-read the differential and its basis after every individual transfer.
Q = QQ[x,y,z,w]
A = aInfAlg taylorComplexDGA {x^2,x*y,y*z,z*w,w^2}
steps = {}
scan(reverse toList(2..5),n -> (
    while true do (
        d := (complex A).dd_n;
        slots := toList(0..<numcols d) ** toList(0..<numrows d);
        unitPosition := position(slots,ij -> isUnit d_(ij#1,ij#0));
        if unitPosition === null then break;
        (i,j) := slots#unitPosition;
        E := contract(A,i,j,n);
        assert(isNormalizedContraction E);
        A = homotopyTransfer E;
        assert(isWellDefined A and checkStasheff A);
        steps = append(steps,n))))
assert(tally steps == tally {5,4,4,4,3,3,3})
assert(apply(6,j -> rank (complex A)_j) == {1,5,7,4,1,0})
assert(aInfOperation(A,{1,1,1}) != 0)
///
