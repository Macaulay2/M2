-- The examples of the documentation nodes lowerBound, RoundTol and
-- recoverSolution and of [JSAG] sections 4 and 5: the values that are unique,
-- and the properties of those that depend on the solver and the rounding.
-- The recovered point of the rational example: doc-apps-recover-rational.m2.

-- lowerBound node: the bound 8, the minimizer x = -1
R = QQ[x];
f = (x-1)^2 + (x+3)^2;
(bound, sol) = lowerBound f;
assert(bound === 8_QQ or (instance(bound, QQ) and bound == 8));
pt = recoverSolution sol;
-- the printed value depends on the solver and the machine; the minimizer is
-- x = -1
assert(#pt == 1 and abs(pt#0#1 + 1) < 1e-3);
assert(f - bound == sosPoly sol);
-- o9: -1 (QQ) and o10: true
R = QQ[x,y]/ideal(x^2 - x, y^2 - y);
f = x - y;
(bound, sol) = lowerBound(f, 2);
assert(instance(bound, QQ) and bound == -1);
assert(f - bound == sosPoly sol);
-- o15: -1 (QQ) and o16: true
R = QQ[x,y];
f = x - y;
h = matrix{{x^2 - x, y^2 - y}};
(bound, sol, mult) = lowerBound(f, h, 2);
assert(instance(bound, QQ) and bound == -1);
assert(f - bound + h*mult == sosPoly sol);
-- o20: (-1/4, ...)
R = QQ[x];
f = (x^2 - x)/(x^2 + 1);
(bound, sol) = lowerBound f;
assert(instance(bound, QQ) and bound == -1/4);

-- RoundTol node: RoundTol 4, 12 and infinity
R = QQ[x,z];
f = x^4 + x^2 + z^6 - 3*x^2*z^2;
(bound, sol) = lowerBound(f, RoundTol => 4);
-- exact, at least -3/16, at most the optimum -729/4096 of the relaxation
assert(instance(bound, QQ) and bound >= -3/16 and bound <= -729/4096);
(bound, sol) = lowerBound(f, RoundTol => 12);
assert(instance(bound, QQ) and bound == -729/4096);
(bound, sol) = lowerBound(f, RoundTol => infinity);
-- the optimum -729/4096 of the relaxation within the solver's accuracy
assert(instance(bound, RR) and abs(bound + 729/4096) < 1e-7);

-- [JSAG] section 4: t = -729/4096; sol#Parameters = | -729/4096 |
R = QQ[x,z];
f = library("Motzkin", {x, 1_R, z});
(t, sol) = lowerBound(f, RoundTol => 12);
assert(t == -729/4096);
Rt = QQ[x,z][tt];
solt = solveSOS(library("Motzkin", {x, 1_Rt, z}) - tt, -tt, RoundTol => 12);
assert(solt#Parameters == matrix{{-729/4096}});

-- recoverSolution node: o4 = {x => 0, y => 1}
R = RR[x,y];
mon = matrix {{1},{x},{y}};
X = matrix(RR, {{1,0,1},{0,0,0},{1,0,1}});
sol = recoverSolution(mon, X);
assert(#sol == 2 and toString sol#0#0 == "x" and toString sol#1#0 == "y");
assert(abs(sol#0#1) < 1e-12 and abs(sol#1#1 - 1) < 1e-12);
