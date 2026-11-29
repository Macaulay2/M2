S = QQ[x];
M = coker matrix{{x^2}}; N = S^2;

-- Equal summands can carry different outer labels, including a single
-- summand. Inclusions and projections select the given occurrence.
A = directSum("first" => M); B = directSum("second" => M);
F = directSum("a" => A, "b" => B);
assert(A == B and indices A == {"first"} and indices B == {"second"})
assert(indices first components F == {"first"} and indices last components F == {"second"})
assert(F^["a"] * F_["a"] == id_A and F^["a"] * F_["b"] == 0)
assert(F^["b"] * F_["b"] == id_B and F^["b"] * F_["a"] == 0)

-- Labeled sums of matrices label their own endpoints. Earlier labeled
-- or unlabeled sums of the same maps and modules remain addressable.
P = directSum(M,N); i = P_[0];
f = id_M; g = id_N;
D = directSum("m" => f,"n" => g);
E = directSum("u" => f,"v" => g);
assert(indices P == {0,1} and P^[0]*i == id_M)
assert(indices source D == {"m","n"} and indices target D == {"m","n"})
assert(indices source E == {"u","v"} and indices target E == {"u","v"})
assert((target D)^["n"] * D * (source D)_["n"] == g)

-- Tensoring with a rank-one identity can reuse the input matrix. Factor
-- labels belong to the returned tensor, including its endpoints.
C = directSum("left" => S^1,"right" => N);
H = directSum("top" => N,"bottom" => S^1);
f = map(H,C,x*id_(S^3));
inc = C_["left"]; pr = H^["bottom"];
T = ("scalar" => id_(S^1)) ** ("map" => f);
assert(T == f and degree T == degree f)
assert(T.cache.indices == {"scalar","map"} and not f.cache.?indices)
assert((source T).cache.indices == T.cache.indices and (target T).cache.indices == T.cache.indices)
assert(indices C == {"left","right"} and C^["left"]*inc == id_(S^1))
assert(indices H == {"top","bottom"} and pr*H_["bottom"] == id_(S^1))

-- A module tensor can already carry a genuine decomposition. Using its
-- factors again with labels must not overwrite that decomposition.
needsPackage "SimplicialModules";
D = tensorwithComponents(C,H);
ks = indices D; k = first ks; inc = D_[k];
assert(not isDirectSum(C**H))
T = ("C" => C) ** ("H" => H);
U = ("other C" => C) ** ("other H" => H);
assert(T == D and T.cache.indices == {"C","H"} and U.cache.indices == {"other C","other H"})
assert(not isLabeledDirectSum T and not isLabeledDirectSum U)
assert(indices D == ks and #ks == 4 and D^[k]*inc == id_(source inc))

-- In the ordinary tensor basis the first block uses coordinates 0 and 2.
-- Follow that block through new names, a quotient, and a sum of complexes.
A = directSum("p" => S^2, "q" => S^{-1}); B = directSum(S^1,S^{-2});
T = tensorwithComponents(A,B); word = {"p",0};
inc = A_["p"] ** B_[0]; pr = A^["p"] ** B^[0];
C = relabelSummands(T,k -> {"renamed",k}); U = unlabelSummands C;
assert(C_[{"renamed",word}] == inc and U_[0] == inc and U^[0] == pr)
R = S/ideal(S_0^2); N = tensorWithLabels(R,C);
assert(N_[{"renamed",word}] == R ** inc and N^[{"renamed",word}] == R ** pr)
headModule = directSum("start" => S^1);
D = directSumWithLabels(headModule,C); outer = directSum(headModule,T);
assert(D_[{"renamed",word}] == outer_[1]*inc and D^[{"renamed",word}] == pr*outer^[1])
assert((directSumWithLabels(S^1,U))_[1] == outer_[1]*inc)
X = complex {S_0*id_T}; Y = complex {S_0*id_headModule};
K = directSumWithLabels(X,Y);
assert((K_0)^[word] * K.dd_1 * (K_1)_[word] == S_0*id_(source inc))
assert(K^[0]*K_[0] == id_X and K^[1]*K_[0] == 0)
