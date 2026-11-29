TEST ///
-- D is exterior on e. In the semifree module on u,c,v of degrees
-- 0,1,2, the relation d(v)=eu+w*c cancels v against eu. The surviving
-- e-action is no longer associative, and its ternary homotopy is ev.
Q = QQ[w]; D = freeDGAlgebra(Q,{{1,1}}); U = underlyingAlgebra D
D = setDiff(D,{0_U},InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
M = freeDGModule(D,{{0,0},{1,0},{2,1}}); W = underlyingAlgebra M
M = setDiff(M,{0,0,U_0*W_0+sub(w,U)*W_1})
assert(isValidDGModule M)
A = aInfAlg D; Y = aInfMod(A,M)
assert(class Y === AInfMod and Y#"algebra" === A and isWellDefined Y and checkStasheff Y)
assert(isWellDefined(sAInfMod Y) and aInfMod M == Y)
E = minimizingEquivalence Y; C = source E; V = target E
p = E#"p"; i = E#"i"; h = E#"h"
assert(isWellDefined E and isNormalizedContraction E)
assert(apply(4,j -> rank C_j) == {1,2,2,1} and apply(4,j -> rank V_j) == {1,1,1,1})
N = homotopyTransfer E
assert(class N === AInfMod and N#"algebra" === A and complex N == V)
assert(isWellDefined N and checkStasheff N and checkStasheff(N,3))
assert(all(values checkHomotopyEquivalence(E,3),v -> v === true))
F = (complex A)_1; e = F_0; T = complex N; u = (T_0)_0; n = aInfOperation N
assert(n_2(e,u) == -w*(T_1)_0 and n_2(e,(T_1)_0) == (T_2)_0)
assert(n_3(e,e,u) == (T_3)_0 and n_1(n_3(e,e,u)) == -w*(T_2)_0)
assert(n_1(n_3(e,e,u)) == n_2(e,n_2(e,u)))
-- Compare to the projection of each binary action and to the one
-- surviving ternary tree, without using the recursive transfer code.
scan(0..2,j -> assert(aInfOperation(N,{1,j}) == p_(j+1)*aInfOperation(Y,{1,j})*(id_F**i_j)))
rightTree = p_3*aInfOperation(Y,{1,2})*(id_F**(h_1*aInfOperation(Y,{1,0})*(id_F**i_0)))
assert(aInfOperation(N,{1,1,0}) == rightTree)
missing = aInfMod(A,V,hashTable select(pairs N#"mm",(j,f) -> #j != 3))
assert(not checkStasheff(missing,3) and not isWellDefined missing)
assert(isWellDefined(sAInfMod N) and aInfMod(homotopyTransfer minimizingEquivalence(sAInfMod Y)) == N)
assert(homotopyTransfer(minimizingEquivalence N) == N)
-- The ternary action lands at the genuine top. Asking for less data
-- keeps the known binary action but no longer supplies the ternary one.
orderTwo = homotopyTransfer(E,TensorOrder=>2)
short = homotopyTransfer(E,LengthLimit=>2)
scan({orderTwo,short},L -> (
    assert(isWellDefined L and checkStasheff L and aInfOperation(L,{1,0}) == aInfOperation(N,{1,0}));
    assert(try(aInfOperation(L,{1,1,0}); false) else true)))
///

TEST ///
-- A longer semifree module with d(v)=eu and d(k)=ev. Cancelling
-- both disks leaves u and ek in degrees zero and five. Two consecutive
-- homotopy edges give the fourth action on (e,e,e,u), with sign -1.
Q = QQ[w]; D = freeDGAlgebra(Q,{{1,1}}); U = underlyingAlgebra D
D = setDiff(D,{0_U},InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
M = freeDGModule(D,{{0,0},{2,1},{4,2}}); W = underlyingAlgebra M
M = setDiff(M,{0,U_0*W_0,U_0*W_1})
A = aInfAlg D; Y = aInfMod(A,M); E = minimizingEquivalence Y; N = homotopyTransfer E
assert(isWellDefined Y and isNormalizedContraction E and isWellDefined N and checkStasheff N)
V = complex N; assert(apply(6,j -> rank V_j) == {1,0,0,0,0,1})
n = aInfOperation N; e = ((complex A)_1)_0; u = (V_0)_0
assert(n_2(e,u) == 0 and n_3(e,e,u) == 0 and n_4(e,e,e,u) == -(V_5)_0)
assert(homotopyTransfer(minimizingEquivalence N) == N)
assert(n_2(1_Q,u) == u and n_4(e,1_Q,e,u) == 0)
-- An even acting element reverses the sign of the two-action tree.
-- Work over Q[t]/(t^2), |t|=2, and let d(v)=t*u with |v|=3.
B = freeDGAlgebra(Q,{{2,1}}); U = underlyingAlgebra B
B = setDiff(B,{0_U},InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
D = B/dgIdeal(B,{U_0^2}); U = underlyingAlgebra D
M = freeDGModule(D,{{0,0},{3,1}}); W = underlyingAlgebra M
M = setDiff(M,{0,U_0*W_0}); A = aInfAlg(D,LengthLimit=>5)
N = homotopyTransfer minimizingEquivalence(aInfMod(A,M,LengthLimit=>5))
V = complex N; n = aInfOperation N; t = ((complex A)_2)_0
assert(isWellDefined N and checkStasheff N and n_3(t,t,(V_0)_0) == -(V_5)_0)
///

TEST ///
-- M is free on u in degree -2 over Q[t], with |t|=2. The same
-- algebra prefix through four supplies tu and t^2u through degree two.
Q = QQ[w]; D = freeDGAlgebra(Q,{{2,1}}); U = underlyingAlgebra D
D = setDiff(D,{0_U},InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
M = freeDGModule(D,{{-2,0}}); A = aInfAlg(D,LengthLimit=>4)
Y = aInfMod(A,M,LengthLimit=>2); E = minimizingEquivalence Y; N = homotopyTransfer E
assert(isWellDefined Y and isNormalizedContraction E and isWellDefined N and checkStasheff N)
assert(isWellDefined(sAInfMod N) and E#"targetThrough" == 2 and E#"sourceThrough" == 2)
V = complex N; assert(concentration V === (-2,2))
n = aInfOperation N; t = ((complex A)_2)_0; u = (V_(-2))_0
assert(n_2(t,u) == (V_0)_0 and n_2(t,n_2(t,u)) == (V_2)_0)
assert(try(n_2(t,(V_2)_0); false) else true)
assert(instance((checkHomotopyEquivalence(E,2))#"sourceHomotopy",String))
assert(all(values checkHomotopyEquivalence(E,1),v -> v === true))
///

TEST ///
-- Adding a closed even variable t to the exterior example makes the
-- module infinite. In the degree-three prefix e*t*u is a top cycle;
-- extending to degree four exposes d(t*v)=e*t*u and kills this class.
Q = QQ[w]; D = freeDGAlgebra(Q,{{1,1},{2,1}}); U = underlyingAlgebra D
D = setDiff(D,{0_U,0_U},InitializeComplex=>false,InitializeDegreeZeroHomology=>false)
M = freeDGModule(D,{{0,0},{2,1}}); W = underlyingAlgebra M
M = setDiff(M,{0,U_0*W_0}); A = aInfAlg(D,LengthLimit=>5)
models = for j from 3 to 5 list (
    X := aInfMod(A,M,LengthLimit=>j);
    E := minimizingEquivalence X;
    N := homotopyTransfer E;
    assert(E#"sourceThrough" == j and E#"targetThrough" == j and isNormalizedContraction E);
    assert(isWellDefined N and checkStasheff N and N.cache#"AInfinityResolutionThrough" == j);
    N)
(X3,X4,X5) = toSequence models
assert(rank (HH_3 complex X3) == 2 and rank (HH_3 complex X4) == 1)
-- The cancellations on the common prefix of lengths four and five
-- agree. Both yield t*u in degree two and n3(e,e,u)=e*v in degree three.
assert(aInfOperation(X4,{2,0}) == aInfOperation(X5,{2,0}))
assert(aInfOperation(X4,{1,1,0}) == aInfOperation(X5,{1,1,0}))
assert(entries aInfOperation(X4,{2,0}) == {{1_Q}} and entries aInfOperation(X4,{1,1,0}) == {{1_Q}})
assert(try(aInfOperation(X4,{2,3}); false) else true)
///

TEST ///
-- Target-side homotopies can be changed without changing the transfer.
-- A source homotopy that produces a higher action on two scalar units
-- cannot give a strictly unital module.
Q = QQ[w]; A = aInfAlg Q; F = Q^1
Y = aInfMod(A,complex {F,F},hashTable{}); C = complex Y
z = map(C,C,0,Degree=>1); k = map(C,C,hashTable{0=>id_F},Degree=>1)
E = homotopyEquivalence(Y,C,{id_C,id_C},{z,k})
assert(isWellDefined E and not isNormalizedContraction E)
N = homotopyTransfer E
assert(isWellDefined N and checkStasheff N and N == Y)
badUnit = homotopyEquivalence(Y,C,{id_C,id_C},{k,z})
assert(isWellDefined badUnit and try(homotopyTransfer badUnit; false) else true)
-- A contractible module over the scalar algebra transfers to zero.
disk = aInfMod(A,complex({F,F},Base=>-2),hashTable{{-1}=>id_F})
E = minimizingEquivalence disk; N = homotopyTransfer E
assert(isNormalizedContraction E and complex N == 0 and isWellDefined N and checkStasheff N)
///

if DGAlgebras.Dictionary#?"taylorComplexDGA" then TEST ///
-- Minimize the regular module over Avramov's Taylor DG algebra while
-- leaving the whole Taylor algebra fixed. Its ternary module action
-- accounts for the associator on every triple in degrees (1,1,1).
Q = QQ[x,y,z,w]; D = taylorComplexDGA {x^2,x*y,y*z,z*w,w^2}
A = aInfAlg D; M = freeDGModule(D,{{0,0}}); Y = aInfMod(A,M)
E = minimizingEquivalence Y; N = homotopyTransfer E
C = complex A; V = complex N; F = C_1
assert(N#"algebra" === A and isNormalizedContraction E and isWellDefined N and checkStasheff N)
rightAction = aInfOperation(N,{1,2})*(id_F**aInfOperation(N,{1,1}))
leftAction = aInfOperation(N,{2,1})*(aInfOperation(A,{1,1})**id_(V_1))
assert(rightAction-leftAction != 0 and V.dd_4*aInfOperation(N,{1,1,1}) == rightAction-leftAction)
n = aInfOperation N
assert(n_3(F_0,F_2,(V_1)_4) == -(V_4)_0)
///
