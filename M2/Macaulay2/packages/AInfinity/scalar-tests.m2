if DGAlgebras.Dictionary#?"taylorComplexDGA" then TEST ///
-- Over k the Taylor differential still has units. Cancelling them gives
-- Tor^S(S/I,k), with its ordinary product and a nonzero ternary operation.
S = QQ[x,y,z,w]
D = taylorComplexDGA {x^2,x*y,y*z,z*w,w^2}
A = aInfAlg D
f = map(QQ,S,{0,0,0,0})
B = baseChange(A,f)
assert(B == QQ ** A and B == aInfAlg baseChange(D,f) and (complex B).dd != 0 and isWellDefined B)
E = minimizingEquivalence B
H = homotopyTransfer E
V = complex H
assert(isNormalizedContraction E and isWellDefined E and isWellDefined H and checkStasheff(H,3))
assert(V.dd == 0 and apply(5,j -> rank V_j) == {1,5,7,4,1})
assert(all(0..5,j -> isIsomorphism(HH_j(E#"p"))))
U = V_1
m = aInfOperation H
assert(m_2(U_0,U_4) == (V_2)_2 and m_3(U_0,U_2,U_4) == -(V_4)_0)
///

TEST ///
-- For the ideal J=(x,y), the fiber J/(x,y)J has two generators even
-- though the inclusion J -> S becomes zero at the origin.
S = QQ[x,y]
J = image vars S
d = map(S^1,J,gens J)
A = aInfAlg(S,complex(J,Base=>1),hashTable{},d)
assert(isWellDefined A)
origin = map(QQ,S,{0,0})
B = baseChange(A,origin)
V = complex B
assert(isWellDefined B and rank V_1 == 2 and V.dd_1 == 0)
assert(origin ** A == B and A ** origin == B)
assert(baseChange(sAInfAlg A,origin) == sAInfAlg B)
unitPoint = baseChange(A,map(QQ,S,{1,0}))
W = complex unitPoint
assert(isWellDefined unitPoint and rank W_1 == 1 and isIsomorphism W.dd_1)
P = QQ[t]
assert(try(baseChange(A,map(QQ,P,{0})); false) else true)
-- After quotienting, the differential is multiplication by the image of
-- x. Tensoring again along the residue map agrees with the direct fiber.
T = S/ideal y
C = aInfAlg(S,complex(S^1,Base=>1),hashTable{},map(S^1,S^1,{{S_0}}))
CT = C ** T
assert(CT == T ** C and CT == baseChange(C,T) and isWellDefined CT)
assert(entries (complex CT).dd_1 == {{T_0}})
assert(baseChange(CT,map(QQ,T,{0,0})) == baseChange(C,origin))
-- Sending all variables to zero defines a fiber only when the point
-- satisfies the relations of the base ring.
Q = QQ[t]
T = Q/ideal(t-1)
X = aInfAlg(T,hashTable{})
assert(try(QQ ** X;false) else true)
assert(isWellDefined baseChange(X,map(QQ,T,{1_QQ})))
U = Q/ideal(Q_0^2)
assert(isWellDefined(QQ ** aInfAlg(U,hashTable{})))
///

TEST ///
-- A shifted module on an even DG generator has independent algebra and
-- module cutoffs. Specializing coefficients keeps both boundaries.
S = QQ[x]
D = freeDGAlgebra(S,{{2,1}})
A = aInfAlg(D,LengthLimit=>4)
M = freeDGModule(D,{{-2,0}})
F = aInfMod(A,M,LengthLimit=>0)
f = map(QQ,S,{0})
B = baseChange(A,f)
N = baseChange(F,f)
assert(isWellDefined B and isWellDefined N and N#"algebra" == B)
assert(baseChange(sAInfMod F,f) == sAInfMod N)
assert(aInfOperation(N,{2,-2}) != 0)
assert(try(aInfOperation(N,{4,-2});false) else true)
assert(try(aInfOperation(B,{2,4});false) else true)
assert((minimizingEquivalence B)#"sourceThrough" == 4)
unary = baseChange(aInfAlg(A,TensorOrder=>1),f)
assert(isWellDefined unary and try(aInfOperation(unary,{2,2});false) else true)
-- The module can also have been built on a shorter algebra. In the
-- common fiber, the degree-two generator still takes its bottom term
-- to the top displayed term. This agrees in both suspension conventions.
A2 = aInfAlg(D,LengthLimit=>2)
F2 = aInfMod(A2,M,LengthLimit=>0)
N2 = baseChange(F2,map(QQ,S,{0}))
(H,K) = homotopyTransfer(minimizingEquivalence B,minimizingEquivalence N2)
assert(isWellDefined H and isWellDefined K and K#"algebra" === H)
assert(aInfOperation(K,{2,-2}) != 0 and try(aInfOperation(K,{2,0});false) else true)
(Hs,Ks) = homotopyTransfer(minimizingEquivalence(sAInfAlg B),minimizingEquivalence(sAInfMod N2))
assert(isWellDefined Ks and aInfAlg Hs == H and aInfMod Ks == K)
-- Specializing the two DG windows at different points does not supply
-- an identification of their undisplayed higher pieces.
otherFiber = baseChange(F2,map(QQ,S,{1}))
assert(try(homotopyTransfer(minimizingEquivalence B,minimizingEquivalence otherFiber);false) else true)
///

TEST ///
-- A ternary product tensored with N sends e,e,e tensor u to z tensor u.
-- The two coefficient generators keep their independent annihilators.
S = QQ[x,y]
L = S^1
C = complex(toList(4:L),Base=>1)
A = aInfAlg(S,C,hashTable{{1,1,1}=>map(L,L**L**L,1)},map(L,L,0))
N = coker matrix{{x,0},{0,y}}
F = A ** N
assert(class F === AInfMod and F#"algebra" === A and isWellDefined F)
assert(N ** A == F and (aInfMod A) ** N == F and N ** (aInfMod A) == F)
e = ((complex A)_1)_0
V = complex F
n = aInfOperation F
scan(0..1,j -> assert(n_3(e,e,(V_1)_j) == (V_4)_j))
assert(x*(V_4)_0 == 0 and y*(V_4)_0 != 0 and y*(V_4)_1 == 0 and x*(V_4)_1 != 0)
G = (sAInfAlg A) ** N
assert(class G === SAInfMod and isWellDefined G and aInfMod G == F)
assert((sAInfMod (aInfMod A)) ** N == G)
-- A higher product already present before scalar extension specializes
-- linearly. The same triple has values zero and a generator in two fibers.
AX = aInfAlg(S,C,hashTable{{1,1,1}=>map(L,L**L**L,{{x}})},map(L,L,0))
assert(isWellDefined AX)
scan({0,1},j -> (
    B := baseChange(AX,map(QQ,S,{j,0}));
    V := complex B; b := (V_1)_0; op := aInfOperation B;
    assert(isWellDefined B and op_3(b,b,b) == j*(V_4)_0)))
-- Tensoring a module concentrated in degree zero cannot create another
-- copy of the regular algebra. The degree-one algebra action is zero.
P = aInfMod(A,complex L,hashTable{})
K = P ** N
assert(isWellDefined K and concentration complex K === (0,0) and (complex K)_0 == L**N)
assert(aInfOperation(K,{1,0}) == 0)
assert(try(A ** (QQ^1);false) else true)
///

TEST ///
-- At (1,0) the ideal J=(x,y) specializes to a line with two
-- presented generators. The product J tensor J -> J given by
-- multiplication specializes to a nonzero square on that line.
S = QQ[x,y]
J = image vars S
incl = map(S^1,J,gens J)
C = complex({J,J},Base=>1)
A = aInfAlg(S,C,hashTable{{1,1}=>map(J,J**J,incl**J)},map(S^1,J,0))
f = map(QQ,S,{1,0})
B = baseChange(A,f)
W = complex B
assert(numgens W_1 == 2 and rank W_1 == 1 and not isFree W and isWellDefined B)
E = minimizingEquivalence B
H = homotopyTransfer E
V = complex H
assert(isNormalizedContraction E and isWellDefined E and isWellDefined H)
assert(isFree V and V.dd == 0 and apply(3,i -> rank V_i) == {1,1,1})
e = (V_1)_0
m = aInfOperation H
assert(m_2(e,e) == (V_2)_0)
-- The disk J --id--> J cancels as well as losing its redundant
-- coordinates; its only surviving homology class is the unit.
Z = baseChange(aInfAlg(S,C,hashTable{{2}=>id_J},map(S^1,J,0)),f)
EZ = minimizingEquivalence Z
HZ = homotopyTransfer EZ
assert(isWellDefined EZ and isWellDefined HZ and apply(3,i -> rank (complex HZ)_i) == {1,0,0})
-- The specialization of S/(x) is a presented zero module at x=1.
F = aInfMod(A,complex(coker matrix{{x}},Base=>-2),hashTable{})
EF = minimizingEquivalence baseChange(F,f)
(H,K) = homotopyTransfer(E,EF)
assert(isWellDefined EF and isWellDefined H and isWellDefined K and complex K == 0)
///
