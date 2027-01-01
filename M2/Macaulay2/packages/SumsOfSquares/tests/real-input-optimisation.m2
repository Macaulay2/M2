-- Optimisation problems with real coefficients: solveSOS(g - t, -t) over
-- RR[x,y][t] and lowerBound over RR give the optimum, as the same problems
-- over QQ do.  For real input the basis of the affine space of Gram matrices
-- comes from a numerical kernel; its vectors are scaled like those of an
-- exact kernel, on which the solver succeeds for these problems.
okStatus = "SDP solved, primal-dual feasible";
R = RR[x,y][t];
use coefficientRing R; use R;
for c in {
    (x^2 - 3*x, -9/4),
    (2*x^2 - 6*x, -9/2),
    ((x-1)^2 + (x+3)^2, 8),
    (x^4 - 4*x, -3),
    (x^2 + y^2 - 2*x, -1),
    (x^2 + x*y + y^2 + x + 9, 26/3),           -- Macaulay2 issue #4107
    (x^4 + y^4 - 4*x*y, -2),
    (x^2 - 3*x + 1, -5/4),
    (x^2 + y^2 + x*y - x - y, -1/3),
    (1.1*x^2 - 3.3*x, -2.475)
    } do (
    sol := solveSOS(c#0 - t, -t);
    assert(sol#Status == okStatus);
    assert(instance(ring sol#GramMatrix, RealField));
    p := (sol#Parameters)_(0,0);
    assert(abs(p - c#1) < 1e-6 * max(1, abs c#1));
    )
-- the same through lowerBound
S = RR[x,y];
use S;
(b, sol) = lowerBound(x^2 + x*y + y^2 + x + 9);
assert(instance(b, RR) and abs(b - 26/3) < 1e-5)
(b, sol) = lowerBound(x^2 + x*y + y^2 + x + 2);
assert(instance(b, RR) and abs(b - 5/3) < 1e-5)
