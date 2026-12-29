TEST ///
-- Reusing a converted object's cache does not certify a change in
-- its multiplication. Killing t*t yields a valid square-zero product
-- on the positive part, but a different action algebra in degree four.
Q = QQ[w]; D = freeDGAlgebra(Q,{{2,2}})
A = aInfAlg(D,LengthLimit=>4); M = freeDGModule(D,{0})
F = aInfMod(A,M); EF = minimizingEquivalence F
zeroProducts = hashTable select(pairs A#"mm",(k,f) -> #k == 1)
bad = new AInfAlg from applyPairs(A,(k,v) -> (k,if k === "mm" then zeroProducts else v))
assert(isWellDefined bad and isWellDefined F and bad.cache === A.cache)
assert(try(homotopyTransfer(minimizingEquivalence bad,EF);false) else true)
assert(try(homotopyTransfer(minimizingEquivalence(sAInfAlg bad),minimizingEquivalence(sAInfMod F));false) else true)
-- An independently converted shorter algebra has no required binary
-- product on (t,t). Compare the shared terms through degree two.
A2 = aInfAlg(D,LengthLimit=>2); F2 = aInfMod(A2,M)
(B,N) = homotopyTransfer(minimizingEquivalence A,minimizingEquivalence F2)
assert(isWellDefined N and N#"algebra" === B and aInfOperation(N,{2,0}) != 0)
-- A unary-only snapshot also leaves the binary operation unspecified,
-- even when the original degree-four term is present.
unary = aInfAlg(A,TensorOrder=>1)
T = aInfMod(unary,complex(Q^1),hashTable{})
(B,N) = homotopyTransfer(minimizingEquivalence bad,minimizingEquivalence T)
assert(isWellDefined N and N#"algebra" === B)
///

TEST ///
-- Both the differential to the scalar ring and the coordinates of a
-- term are part of the comparison. These altered exterior algebras
-- pass the checker individually and retain the original DG provenance.
Q = QQ[x]; D = freeDGAlgebra(Q,{{1,1}})
A = aInfAlg D; F = aInfMod(A,freeDGModule(D,{0})); EF = minimizingEquivalence F
d = A#"d"; bad = new AInfAlg from applyPairs(A,(k,v) ->
    (k,if k === "d" then map(target d,source d,{{x}}) else v))
assert(isWellDefined bad and try(homotopyTransfer(minimizingEquivalence bad,EF);false) else true)
P = Q^{2:-1}
wide = aInfAlg(Q,complex(P,Base=>1),hashTable{},map(Q^1,P,0))
wide = new AInfAlg from applyPairs(wide,(k,v) -> (k,if k === cache then A.cache else v))
assert(isWellDefined wide and try(homotopyTransfer(minimizingEquivalence wide,EF);false) else true)
///
