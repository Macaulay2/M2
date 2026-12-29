-- Core module labels are independent of the packages which use them.
S = QQ[x,y];
A = S^{2:-2}; B = S^1;
F = directSum("a" => A, {2,0} => B);
assert(isLabeledDirectSum F and summandLabels F === {"a",{2,0}})
assert(labeledComponents F === {("a",A),({2,0},B)})
assert((summandsByLabel F)#{2,0} === B)
assert(summandLabels B === {null} and not isLabeledDirectSum B)
assert(labeledComponents B === {(null,B)})
assert(summandLabels directSum(A,B) === {0,1})

inc = F_["a"]; proj = F^["a"];
G = relabelSummands(F,k -> {k});
U = unlabelSummands G;
assert(summandLabels G === {{"a"},{{2,0}}} and summandLabels U === {0,1})
assert(proj * inc == id_A and F_["a"] == inc and F^["a"] == proj)
assert(components U === {A,B} and degrees G == degrees F)
assert(G^[{"a"}] * G_[{"a"}] == id_A and U^[0] * U_[0] == id_A)
assert(summandLabels F === {"a",{2,0}})
assert(try (relabelSummands(F,k -> 0); false) else true)
assert(try (summandsByLabel directSum("i" => A, "i" => B); false) else true)

M = directSum(0 => A); N = directSum("n" => B);
D = directSumWithLabels(M,N);
assert(directSumWithLabels {M,N} === D and summandLabels directSumWithLabels {M} === {0})
assert(summandLabels directSumWithLabels M === {0})
assert(summandLabels D === {0,"n"} and components D === {M,N})
assert(D^[0]*D_[0] == id_M and D^["n"]*D_[0] == 0)
assert(summandLabels directSumWithLabels {B,A} === {0,1})
assert(try (directSumWithLabels {M,M}; false) else true)
assert(try (directSumWithLabels {}; false) else true)

R = S/ideal(x*y);
T = tensorWithLabels(R,F);
assert(ring T === R and summandLabels T === summandLabels F)
assert(degrees T == degrees F and T^["a"]*T_["a"] == id_(R**A))
assert(tensorWithLabels(R,B) == R**B)
assert(not isLabeledDirectSum tensorWithLabels(R,directSum(A,B)))

-- The decomposition is part of the presentation. Equal free modules can
-- have different labels, computed maps, and package-specific cache entries.
leftModule = directSum("x" => S^1, "y" => S^1);
rightModule = directSum("y" => S^1, "x" => S^1);
leftModule.cache#"extra data" = {"first", dual leftModule};
rightModule.cache#"extra data" = {"second", id_rightModule};
leftModule.cache#"summandGeneratorPositions" = "private data from another package";
p = leftModule^["x"]; q = rightModule^["x"];
both = directSum("left" => leftModule, "right" => rightModule);
changed = tensorWithLabels(R,both);
L = (summandsByLabel changed)#"left"; U = (summandsByLabel changed)#"right";
assert(summandLabels L === {"x","y"} and summandLabels U === {"y","x"})
assert(L^["x"] == R ** p and U^["x"] == R ** q and p != q)
assert(leftModule^["x"] == p and rightModule^["x"] == q)
assert(leftModule.cache#"extra data" === {"first", dual leftModule})
assert(rightModule.cache#"extra data" === {"second", id_rightModule})

-- Computed decompositions can mark an indecomposable as its own summand.
-- A single labeled wrapper also compares equal to its underlying module.
leaf = S^1;
leaf.cache.components = {leaf};
wrapper = directSum("leaf" => leaf);
assert(wrapper === leaf)
V = tensorWithLabels(R,directSum("wrapper" => wrapper));
inner = (summandsByLabel V)#"wrapper";
assert(summandLabels inner === {"leaf"} and inner^["leaf"] * inner_["leaf"] == id_(R^1))
assert((components leaf)#0 === leaf and summandLabels wrapper === {"leaf"})
