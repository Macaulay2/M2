-* no-capture-flag *-
-- A solution that CSDP did not compute to its tolerance (status "SDP failed,
-- inaccurate solution": its best iterate) is used only through the exact
-- rounding.  For rational input it gives an exact certificate when the
-- rounding succeeds and no solution otherwise; with RoundTol => infinity and
-- for real input it gives no solution.  A wrapper around the reader of
-- CSDP's output reports every solution of CSDP as inaccurate.
-- (no-capture-flag: the wrapper replaces a function of
-- SemidefiniteProgramming for the rest of the process.)
debug SemidefiniteProgramming
debug SumsOfSquares
readCSDP0 = readCSDP;
readCSDP = (fout, fout2, n, v) -> (
    (X, y, Z, st) := readCSDP0(fout, fout2, n, v);
    if st == StatusFeas then st = StatusInaccurate;
    (X, y, Z, st));
inacc = "SDP failed, inaccurate solution";
noSolution = sol -> sol#GramMatrix === null and sol#Parameters === null and sol#Status == inacc;

-- feasibility: an exact certificate, in image and in kernel form
R = QQ[x,y];
f = 2*x^4 + 5*y^4 - 2*x^2*y^2 + 2*x^3*y;
sol = solveSOS(f, Solver => "CSDP");
assert(sol#Status == inacc and ring sol#GramMatrix === QQ and f == sosPoly sol);
for kf in {false, true} do (
    sol = rawSolveSOS(matrix{{f}}, KernelForm => kf, Solver => "CSDP");
    assert(sol#Status == inacc and ring sol#GramMatrix === QQ and f == sosPoly sol));

-- optimisation: an exact bound with its certificate
g = (x-1)^2 + (x+3)^2;
(b, sol) = lowerBound(g, Solver => "CSDP");
assert(instance(b, QQ) and b <= 8 and g - b == sosPoly sol and sol#Status == inacc);
S = QQ[x,y][t];
use coefficientRing S; use S;
sol = solveSOS(x^2 - 3*x - t, -t, RoundTol => 12, Solver => "CSDP");
assert(ring sol#Parameters === QQ and (sol#Parameters)_(0,0) <= -9/4);
use R;

-- no rounding: no solution
assert noSolution solveSOS(f, RoundTol => infinity, Solver => "CSDP");
(b, sol) = lowerBound(g, RoundTol => infinity, Solver => "CSDP");
assert(b === null and noSolution sol);

-- real input: no solution
RRxy = RR[x,y];
assert noSolution solveSOS(sub(f, RRxy), Solver => "CSDP");
(b, sol) = lowerBound(sub(g, RRxy), Solver => "CSDP");
assert(b === null and noSolution sol);

-- the rounding fails: Scheiderer's polynomial is SOS but has no rational
-- decomposition, so no solution (with an accurate solution: a real one)
h = library("Scheiderer", QQ[x,y,z]);
assert noSolution solveSOS(h, Solver => "CSDP");
for kf in {false, true} do
    assert noSolution rawSolveSOS(matrix{{h}}, KernelForm => kf, Solver => "CSDP");

-- sosInIdeal (the trace normalisation): an exact certificate
R = QQ[x,y,z];
hI = matrix{{x^2 - 4*x + 2*y^2, 2*z^2 - y^2 + 2}};
(sol, mult) = sosInIdeal(hI, 2, Solver => "CSDP");
assert(sol#Status == inacc and ring sol#GramMatrix === QQ and hI * mult == sosPoly sol);

readCSDP = readCSDP0;
