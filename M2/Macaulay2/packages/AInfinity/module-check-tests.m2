TEST ///
-- The same module snapshot can come from the DG module, from an
-- existing converted window, or from a change of suspension convention.
Q = QQ[w]; D = freeDGAlgebra(Q,{{2,1}})
M = freeDGModule(D,{{-2,0}})
A = aInfAlg(D,LengthLimit=>6); F = aInfMod(A,M,LengthLimit=>4)
short = aInfMod(F,LengthLimit=>0); directWindow = aInfMod(A,M,LengthLimit=>0)
assert(short == directWindow and isWellDefined short)
assert(aInfMod(sAInfMod(F,LengthLimit=>0)) == short)
assert(aInfMod(sAInfMod F,LengthLimit=>0) == short)
E = minimizingEquivalence(M,LengthLimit=>0); E1 = minimizingEquivalence(F,LengthLimit=>0)
assert(E#"sourceThrough" == 0 and E#"targetThrough" == 0 and isWellDefined E and isWellDefined E1)
assert(source E == source E1 and target E == target E1 and isWellDefined(homotopyTransfer E))
-- Preserving a window also preserves which higher degrees are unknown.
assert(try(aInfOperation(short,{2,0});false) else true)
assert(try(aInfOperation(short,{8,-2});false) else true)
assert(isWellDefined aInfMod(F,LengthLimit=>-3))
///

TEST ///
-- A relation on a module input has to descend through every action.
Q = QQ[x]; A = aInfAlg Q; L = coker matrix{{x}}
C = complex({Q^1,L}, Base=>0)
F = aInfMod(A,C,hashTable{})
G = aInfMod(A,C,hashTable{{1} => map(Q^1,L,{{1_Q}})})
assert(isWellDefined F and not isWellDefined G and not isWellDefined sAInfMod G)
-- A converted, nonfree module can be transferred along the identity.
-- Minimizing requires free underlying terms over the scalar ring.
D = freeDGAlgebra(Q,{{1,1}}); M = koszulComplexDGM(D,L)
Y = aInfMod M; C = complex Y; z = map(C,C,0,Degree=>1)
N = homotopyTransfer homotopyEquivalence(Y,C,{id_C,id_C},{z,z})
assert(isWellDefined N and ann (complex N)_1 == ideal x)
assert(try(minimizingEquivalence M;false) else true)
///
