-- RoundTol <= 0 in optimisation problems: the bound is rounded to multiples
-- of 2^-RoundTol
R = QQ[x];
assert(first lowerBound(x^2 - 4*x, RoundTol => 0) == -4);
b = first lowerBound(x^2 - 4*x, RoundTol => -3);
assert(b <= -4 and b >= -4 - 2^3);
S = QQ[x][t];
assert((solveSOS(x^2 - 4*x - t, -t, RoundTol => 0))#Parameters == matrix(QQ, {{-4}}));
-- a user-given monomial vector whose forced zeros leave a problem on which
-- the solver can get stuck: solved once more without the reductions
S = QQ[x,y][t];
for mon in {matrix{{x^2},{x*y},{y^2},{x},{y},{1}}, matrix{{x^2},{x*y},{y^2},{1}}} do (
    sol := solveSOS(x^4 + t*x^2*y^2 + y^4, t, mon);
    assert(sol#Parameters =!= null and abs(sol#Parameters_(0,0) + 2) < 1e-6));
