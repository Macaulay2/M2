-- recoverSolution for two minimizers p and -p.
-- The moment matrix of the two points has rank two.  Its blocks of the
-- monomials of even and of odd degree have rank one, and the block of the
-- variables is p p^T, with first moments 0: one of the two points is
-- returned, with the message for a moment matrix that is not rank one.
R = QQ[t];
(b, sol) = lowerBound((t^2-1)^2);
(err, out) = capture "pt = recoverSolution sol;";
assert(not err and match("not rank one", out));
assert(abs(abs(pt#0#1) - 1) < 1e-2);

-- x^2 + y^2 on the hyperbola x*y = 1 is minimal at (1,1) and (-1,-1)
S = QQ[x,y];
(b, sol, mult) = lowerBound(x^2+y^2, matrix{{x*y-1}}, 2);
(err, out) = capture "pt = recoverSolution sol;";
assert(not err and match("not rank one", out));
assert(abs(pt#0#1 - pt#1#1) < 1e-2 and abs(pt#0#1 * pt#1#1 - 1) < 1e-2);

-- two points close to the origin, 1/100 and -1/100
use R;
(b, sol, mult) = lowerBound(-10000*t^2, matrix{{t^4 - 1/100^4}}, 4);
(err, out) = capture "pt = recoverSolution sol;";
assert(not err and match("not rank one", out));
assert(abs(abs(pt#0#1) - 1/100) < 1e-4);

-- the points (1/100, 0) and (-1/100, 0) in the first relaxation: the moment
-- matrix on (1, x, y) is also that of the origin with a free moment of
-- x^2; the message is printed
use S;
(b, sol, mult) = lowerBound(10000*(y^2-x^2), matrix{{x^2+y^2-1/10000}}, 2);
(err, out) = capture "pt = recoverSolution sol;";
assert(not err and match("not rank one", out));

-- x^2 (x^2-1)^2 has the minimizers -1, 0, 1: the points +-sqrt(L(x^2)) are
-- not in the support of the moment matrix, and the first moment 0 is
-- returned
use R;
(b, sol) = lowerBound(t^2*(t^2-1)^2);
(err, out) = capture "pt = recoverSolution sol;";
assert(not err and match("not rank one", out));
assert(abs(pt#0#1) < 1e-2);

-- a point with a second moment that is too large for it: the first moments
mon = matrix{{1_S},{x},{y}};
m1 = matrix(RR, {{1},{1},{2}});
(err, out) = capture "pt = recoverSolution(mon, m1 * transpose m1 + matrix(RR, {{0,0,0},{0,0,0},{0,0,70}}));";
assert(not err and match("not rank one", out));
assert(abs(pt#0#1 - 1) < 1e-8 and abs(pt#1#1 - 2) < 1e-8);

-- one point: no message
(err, out) = capture "pt = recoverSolution(mon, m1 * transpose m1);";
assert(not err and not match("not rank one", out));
assert(abs(pt#0#1 - 1) < 1e-8 and abs(pt#1#1 - 2) < 1e-8);
