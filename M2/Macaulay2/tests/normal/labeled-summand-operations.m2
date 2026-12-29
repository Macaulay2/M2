-- Whole summands can be zero, presented, or embedded submodules.
S = QQ[x,y];
residue = coker vars S; maximal = image vars S;
pair = (symbol vertex,2); empty = {}; singleton = {2};
M = directSum(null => residue, empty => S^0, pair => maximal, singleton => S^{-2});
ks = {null,empty,pair,singleton};
assert(summandLabels M === ks)
assert(components M === {residue,S^0,maximal,S^{-2}})
assert(all(ks,k -> M^[k]*M_[k] == id_((summandsByLabel M)#k)))
assert(all(ks,k -> isWellDefined M_[k] and isWellDefined M^[k]))
assert(sum apply(ks,k -> M_[k]*M^[k]) == id_M)
assert(M^[pair]*M_[null] == 0 and source M_[empty] == S^0)
-- Reversing the selected order must reverse both block axes.
P = M_[singleton,pair,null]; Q = M^[singleton,pair,null];
assert(Q*P == id_(source P) and summandLabels source P === {singleton,pair,null})
assert(P_[pair] == M_[pair] and Q^[null] == M^[null])

-- An undecorated module contributes the single label null when combined
-- with an explicitly named sum. A positional sum contributes integer labels.
U = directSum("group" => M);
mixed = directSumWithLabels(U,S^1,directSum(S^{-1},S^{-2}));
assert(summandLabels mixed === {"group",null,0,1})
assert((summandsByLabel mixed)#"group" === U)
assert(try (directSumWithLabels(M,S^1);false) else true)
assert(try (directSumWithLabels(U,S^1,S^2);false) else true)
assert(try (directSumWithLabels(directSum(0 => residue),directSum(S^1,S^2));false) else true)

-- Factor labels on a tensor product are not labels of direct summands.
tProd = ("a" => S^2) ** ("b" => S^{-2});
assert(not isDirectSum tProd and not isLabeledDirectSum tProd)
assert(summandLabels tProd === {null} and unlabelSummands tProd === tProd)
assert(summandLabels directSumWithLabels(tProd,S^1) === {0,1})

-- Extension of scalars preserves the named blocks at each level. The
-- compositions of the two outer and inner maps are the original maps
-- tensored with R, including for the embedded nonfree ideal.
R = S/(x^2);
outer = directSum("group" => M,"tail" => S^{-1});
V = tensorWithLabels(R,outer); W = (summandsByLabel V)#"group";
assert(summandLabels V === {"group","tail"} and summandLabels W === ks)
assert(all(ks,k -> (summandsByLabel W)#k == R ** (summandsByLabel M)#k))
assert(sum apply(ks,k -> W_[k]*W^[k]) == id_W)
scan(ks,k -> (
    inc := V_["group"]*W_[k]; proj := W^[k]*V^["group"];
    assert(inc == R ** (outer_["group"]*M_[k]));
    assert(proj == R ** (M^[k]*outer^["group"]));
    assert(proj*inc == id_((summandsByLabel W)#k))))
plainOuter = directSum(M,S^1);
changed = tensorWithLabels(R,plainOuter);
assert(not isLabeledDirectSum changed and summandLabels changed === {0,1})
assert(summandLabels((components changed)#0) === ks)

-- At (1,0) the original residue-field summand becomes zero. Its label
-- still identifies that zero block in the decomposition.
T = S/ideal(S_0-1,S_1);
fiber = tensorWithLabels(T,M);
assert(summandLabels fiber === ks and (summandsByLabel fiber)#null == 0)
assert(fiber_[null]*fiber^[null] == 0 and sum apply(ks,k -> fiber_[k]*fiber^[k]) == id_fiber)
