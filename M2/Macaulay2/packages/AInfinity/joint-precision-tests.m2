TEST ///
-- The source algebra is exterior on e,f. Even if only algebra degree
-- one is requested, e still acts on the second module generator in
-- degree four. Checking associativity there would need the algebra
-- product in degree two.
Q = QQ[w]; D = freeDGAlgebra(Q,{{1,1},{1,1}})
M = freeDGModule(D,{{0,0},{4,0}}); A = aInfAlg D; F = aInfMod(A,M)
EA = minimizingEquivalence A; EF = minimizingEquivalence F
(B,N) = homotopyTransfer(EA,EF,LengthLimit=>{1,5})
assert(N#"algebra" === B and isWellDefined N and checkStasheff N)
assert(try(aInfOperation(B,{1,1});false) else true)
act = aInfOperation(N,{1,4})
assert(act != 0 and act == aInfOperation(F,{1,4}))
d = aInfOperation N; e = ((complex B)_1)_0; u = ((complex N)_4)_0
assert(d_2(e,u) == act*(e**u))
-- The bounds apply to an action on the given word and survive
-- a change of convention, an actual degree shift, and a typed copy.
assert(aInfMod(sAInfMod N) == N and aInfOperation(aInfMod N,{1,4}) == act)
assert(aInfOperation(N[2],{1,2}) == act)
assert(try(aInfOperation(N[2],{1,3});false) else true)
assert(try(aInfOperation(aInfMod(N,LengthLimit=>4),{1,4});false) else true)
-- A second transfer over the fixed algebra and a second paired
-- identity transfer retain the action on this high generator.
assert(aInfOperation(homotopyTransfer minimizingEquivalence N,{1,4}) == act)
(B2,N2) = homotopyTransfer(minimizingEquivalence B,minimizingEquivalence N)
assert(aInfOperation(N2,{1,4}) == act and isWellDefined N2)
///

TEST ///
-- Here the *source equivalence* only knows the algebra through
-- degree two. A binary action of e on a high module generator is
-- known. The ternary action on (e,e,u_0) needs h(e^2) in degree three.
Q = QQ[w]; P = Q^1
A = aInfAlg(Q,complex({P,P,P},Base=>1),hashTable{{3}=>id_P,{1,1}=>map(P,P**P,1)},map(P,P,0))
C = complex{P,Q^0,Q^0,P,P,P}
F = aInfMod(A,C,hashTable{{3,0}=>map(P,P**P,1),{1,4}=>map(P,P**P,1)})
EA = minimizingEquivalence A; EF = minimizingEquivalence F
shortEA = homotopyEquivalence(A,target EA,{EA#"p",EA#"i"},{EA#"h",EA#"k"},SourceLimit=>2)
(B,N) = homotopyTransfer(shortEA,EF)
assert(isWellDefined N and entries aInfOperation(N,{1,4}) == {{1_Q}})
assert(try(aInfOperation(N,{1,1,0});false) else true)
assert(try(aInfOperation(aInfMod(sAInfMod N),{1,1,0});false) else true)
assert(try(aInfOperation(N[2],{1,1,-2});false) else true)
///

TEST ///
-- The algebra target retains a degree-two generator. Requesting only
-- unary algebra data leaves its binary product unknown, but the trees
-- for the ternary module action can still be evaluated in the source.
Q = QQ[w]; P = Q^1; T = Q^2
inc = map(T,P,{{1_Q},{0_Q}})
A = aInfAlg(Q,complex({P,T,P},Base=>1),hashTable{
    {3}=>inc,{1,1}=>map(T,P**P,inc)},map(P,P,0))
F = aInfMod(A,complex{P,Q^0,Q^0,P},hashTable{{3,0}=>map(P,P**P,1)})
(B,N) = homotopyTransfer(minimizingEquivalence A,minimizingEquivalence F,TensorOrder=>{1,3})
assert(isWellDefined N and entries aInfOperation(N,{1,1,0}) == {{1_Q}})
assert(try(aInfOperation(B,{1,1});false) else true)
assert(checkStasheff(N,2) and try(checkStasheff(N,3);false) else true)
assert(aInfOperation(homotopyTransfer minimizingEquivalence N,{1,1,0}) == aInfOperation(N,{1,1,0}))
assert(try(aInfOperation(aInfMod(N,TensorOrder=>2),{1,1,0});false) else true)
///

TEST ///
-- a^2=d(b) in the algebra, and b*v=d(t) in the module. The one
-- nonzero tree for n4 uses both h_A(a^2)=b and h_M(b*v)=t.
Q = QQ[x]; P = Q^1
A = aInfAlg(Q,complex({P,P,P},Base=>1),hashTable{{3}=>id_P,{1,1}=>map(P,P**P,1)},map(P,P,0))
W = complex{P,Q^0,Q^0,P,P,P}
F = aInfMod(A,W,hashTable{{4}=>id_P,{3,0}=>map(P,P**P,1),{1,4}=>map(P,P**P,1)})
(B,N) = homotopyTransfer(minimizingEquivalence A,minimizingEquivalence F)
assert(isWellDefined B and isWellDefined N and entries aInfOperation(N,{1,1,1,0}) == {{-1_Q}})
(Bs,Ns) = homotopyTransfer(minimizingEquivalence(sAInfAlg A),minimizingEquivalence(sAInfMod F))
assert(aInfAlg Bs == B and aInfMod Ns == N)
///
