TEST ///
-- The three visible positive Koszul degrees contain a nonzero triple wedge.
-- A fourth exterior generator makes degree three a genuine cutoff.
Q = QQ[x,y,z,w]
D = koszulComplexDGA ideal vars Q
A = aInfAlg(D,LengthLimit=>3)
B = sAInfAlg A
F = aInfMod A
G = sAInfMod B
assert(A == aInfAlg B and B == sAInfAlg aInfAlg B)
assert(checkStasheff A and checkStasheff B and checkStasheff F and checkStasheff G)
assert(F == aInfMod G and G == sAInfMod F)
assert(checkStasheff(G[2]) and G[2][-2] == G)
assert(checkStasheff(A,4) and checkStasheff(F,9))

-- Alter just one bracketing in degree three. A check that always stops
-- short of the top degree would incorrectly accept the associator.
badOps = applyPairs(A#"mm",(k,v) -> (k,if k == {2,1} then 0*v else v))
bad = new AInfAlg from applyPairs(A,(k,v) -> (k,if k === "mm" then badOps else v))
assert(not checkStasheff(bad,3) and not checkStasheff(sAInfAlg bad,3))
assert(not checkStasheff(aInfMod bad,3))

-- Forgetting the product and knowing the product are different precisions.
unary = aInfAlg(A,TensorOrder=>1)
assert(unary != A and unary == aInfAlg sAInfAlg unary)
assert(checkStasheff(unary,1))
assert(try(checkStasheff(unary,2);false) else true)
assert(try(aInfOperation(unary,{1,1});false) else true)
assert(aInfAlg(A,TensorOrder=>2) == A)

-- A copy may narrow the window. Changes of convention and regular
-- module suspension preserve exactly which Burke terms are available.
short = aInfAlg(A,LengthLimit=>2)
assert(short == aInfAlg(D,LengthLimit=>2))
assert(try(aInfOperation(short,{1,2});false) else true)
assert(checkStasheff short and checkStasheff(aInfMod short))
assert(burkeModule(Q,B,G,3) != 0)
assert(try(burkeModule(Q,B,G,4);false) else true)
assert(try(burkeDifferential(Q,B,G[2],2);false) else true)

onlyUnit = aInfAlg(A,LengthLimit=>0)
assert(onlyUnit == aInfAlg(D,LengthLimit=>0))
assert(concentration complex onlyUnit === (0,0))
assert(concentration complex sAInfAlg onlyUnit === (1,1))
assert(concentration complex aInfMod onlyUnit === (0,0))
assert(onlyUnit == aInfAlg(sAInfAlg(B,LengthLimit=>0)))
assert(try(aInfOperation(onlyUnit,{1});false) else true)
-- A module lift in degree one would need the as-yet unseen algebra
-- generators. Its unary complex alone does not determine that action.
K = complex {vars Q}
assert(try(sAInfModModel(sAInfAlg onlyUnit,coker vars Q,K,LengthLimit=>1,Check=>false);false) else true)
///
