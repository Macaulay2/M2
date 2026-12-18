TEST ///
-- The minimized algebra ends in degree one, but the algebra inclusion
-- on (e,e) uses h(e^2)=y in degree three of the original algebra.
Q = QQ[w]; P = Q^1
A = aInfAlg(Q,complex({P,P,P},Base=>1),hashTable{{3}=>id_P,{1,1}=>map(P,P**P,1)},map(P,P,0))
F = aInfMod(A,complex{P,Q^0,Q^0,P},hashTable{{3,0}=>map(P,P**P,1)})
EA = minimizingEquivalence A; EF = minimizingEquivalence F
assert(max target EA == 1 and max target EF == 3)
(B,N) = homotopyTransfer(EA,EF,LengthLimit=>{1,3})
e = ((complex B)_1)_0; u = ((complex N)_0)_0; n = aInfOperation N
assert(N#"algebra" === B and n_3(e,e,u) == ((complex N)_3)_0)
assert(checkStasheff N and isWellDefined N)
-- When the *source* is known only through degree two, that same
-- higher inclusion component and hence this ternary action are unknown.
shortEA = homotopyEquivalence(A,target EA,{EA#"p",EA#"i"},{EA#"h",EA#"k"},SourceLimit=>2)
(Bshort,Nshort) = homotopyTransfer(shortEA,EF)
assert(Bshort == B and isWellDefined Nshort and (complex Nshort)_3 == P)
assert(try(aInfOperation(Nshort,{1,1,0});false) else true)
assert(aInfOperation(Nshort,{1,0}) == 0)
-- Shifting the module bottom to -2 moves the same action to degree 1.
-- It still needs the original algebra in degree 3.
negEF = minimizingEquivalence(F[2])
(B,negN) = homotopyTransfer(EA,negEF)
assert(entries aInfOperation(negN,{1,1,-2}) == {{1_Q}})
(Bshort,shortNegN) = homotopyTransfer(shortEA,negEF)
assert(isWellDefined shortNegN and try(aInfOperation(shortNegN,{1,1,-2});false) else true)
-- A different multiplication on the same graded algebra is an
-- incompatible acting algebra for the supplied module.
other = aInfAlg(Q,A#"natural",hashTable{{3}=>id_P},A#"d")
assert(try(homotopyTransfer(minimizingEquivalence other,EF);false) else true)
assert(try(homotopyTransfer(EF,EA);false) else true)
assert(try(homotopyTransfer(EA,minimizingEquivalence(sAInfMod F));false) else true)
assert(try(homotopyTransfer(EA,EF,LengthLimit=>{1});false) else true)
assert(try(homotopyTransfer(EA,EF,LengthLimit=>{-1,3});false) else true)
assert(try(homotopyTransfer(EA,EF,TensorOrder=>{2,0});false) else true)
///

TEST ///
-- The unit trees on the algebra cancel, yet h_A(1)=e acts on a
-- regular module input and gives a nonzero ternary action on (1,1,u).
Q = QQ[w]; P = Q^1
A = aInfAlg(Q,complex(P,Base=>1),hashTable{},map(P,P,0)); C = complex A
z = map(C,C,0,Degree=>1); h = map(C,C,hashTable{0=>id_P},Degree=>1)
EA = homotopyEquivalence(A,C,{id_C,id_C},{h,z})
F = aInfMod A; EF = minimizingEquivalence F
assert(isWellDefined EA and not isNormalizedContraction EA and homotopyTransfer EA == A)
assert(entries aInfOperation(F,{1,0}) == {{1_Q}})
assert(try(homotopyTransfer(EA,EF);false) else true)
///

if DGAlgebras.Dictionary#?"taylorComplexDGA" then TEST ///
-- The shifted regular module starts in degree one. Its genuine
-- minimized top is three, while the minimized Taylor algebra ends in two.
Q = QQ[x,y]; D = taylorComplexDGA {x^2,x*y,y^2}; A = aInfAlg D
F = aInfMod(A,freeDGModule(D,{{1,0}}))
EA = minimizingEquivalence A; EF = minimizingEquivalence F
(B,N) = homotopyTransfer(EA,EF)
assert(max complex B == 2 and max complex N == 3)
(B1,N2) = homotopyTransfer(EA,EF,LengthLimit=>{1,2})
assert(isWellDefined B1 and isWellDefined N2 and checkStasheff N2)
assert(B1.cache#"AInfinityResolutionThrough" == 1 and N2.cache#"AInfinityResolutionThrough" == 2)
assert(aInfOperation(N2,{1,1}) == aInfOperation(N,{1,1}))
assert(try(aInfOperation(B1,{1,1});false) else true)
assert(try(aInfOperation(N2,{2,1});false) else true)
-- Increase only the algebra window. Its binary product becomes known;
-- the module output in degree three still lies outside the snapshot.
(B2,N2) = homotopyTransfer(EA,EF,LengthLimit=>2)
assert(B2 == B and aInfOperation(B2,{1,1}) == aInfOperation(B,{1,1}))
assert(try(aInfOperation(N2,{2,1});false) else true)
-- Vary arities separately: a binary module action needs only the
-- linear part of the algebra inclusion. The algebra product has two inputs.
(Ba,Na) = homotopyTransfer(EA,EF,TensorOrder=>{1,2})
assert(aInfOperation(Na,{1,1}) == aInfOperation(N,{1,1}))
assert(try(aInfOperation(Ba,{1,1});false) else true)
(Ba,Na) = homotopyTransfer(EA,EF,TensorOrder=>{2,1})
assert(aInfOperation(Ba,{1,1}) == aInfOperation(B,{1,1}))
assert(try(aInfOperation(Na,{1,1});false) else true)
///

TEST ///
-- A free module generated in degree -2 over D=Q[t], |t|=2, has terms
-- u,tu,t^2u in degrees -2,0,2. Neither prefix exhausts the DG module.
Q = QQ[w]; D = freeDGAlgebra(Q,{{2,1}})
M = freeDGModule(D,{{-2,0}}); A = aInfAlg(D,LengthLimit=>4)
F = aInfMod(A,M,LengthLimit=>2); EA = minimizingEquivalence A; EF = minimizingEquivalence F
(B,N) = homotopyTransfer(EA,EF)
assert(isWellDefined N and N.cache#"AInfinityResolutionThrough" == 2 and B.cache#"AInfinityResolutionThrough" == 4)
t = ((complex B)_2)_0; u = ((complex N)_(-2))_0; n = aInfOperation N
assert(n_2(t,n_2(t,u)) == ((complex N)_2)_0)
assert(try(aInfOperation(N,{6,-2});false) else true)
assert(try(aInfOperation(N,{2,2});false) else true)
-- The two source windows may be independent conversions of the same
-- DG algebra. Their common part still determines tu in degree zero.
shortEA = minimizingEquivalence aInfAlg(D,LengthLimit=>2)
(B2,N2) = homotopyTransfer(shortEA,EF)
assert(isWellDefined N2 and N2#"algebra" === B2 and aInfOperation(N2,{2,-2}) == aInfOperation(N,{2,-2}))
assert(try(aInfOperation(N2,{4,-2});false) else true)
(Bneg,Nneg) = homotopyTransfer(EA,EF,LengthLimit=>{4,-1})
assert(Bneg == B and isWellDefined Nneg and max complex Nneg == -1)
assert(try(aInfOperation(Nneg,{2,-2});false) else true)
///
