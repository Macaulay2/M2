-- recoverSolution when every Gram matrix has a zero row at a variable.
-- f = (y-1)^2 + (x*y-y)^2 has the minimum 0, attained only at (1,1).  It has
-- no terms x^4 and x^2, so in a Gram matrix of f - t on the monomials of
-- degree <= 2 the diagonal entries of x^2 and then of x are 0.  The moment
-- of x is still determined by the moment matrix on these monomials: it is
-- positive semidefinite and its entries at (x,y) and (1,x*y) are the same
-- moment.
near = (pt, p) -> all(#p, i -> abs(pt#i#1 - p#i) < 1e-2);

R = QQ[x,y];
f = (y-1)^2 + (x*y-y)^2;
(b, sol) = lowerBound(f, 4);
assert(b <= 0 and b >= -1e-6);
assert near(recoverSolution sol, {1, 1});

-- minimum 0 only at (1/2, 2)
f = (x*y-1)^2 + (y-2)^2;
(b, sol) = lowerBound(f, 4);
assert near(recoverSolution sol, {1/2, 2});

-- real coefficients
RR2 = RR[x,y];
f = (y-1)^2 + (x*y-y)^2;
(b, sol) = lowerBound(f, 4);
assert near(recoverSolution sol, {1, 1});

-- an equation fixes the variable: (x-1)^2 on the parabola y = x^2 has the
-- minimum 0 at (1,1), and no Gram matrix on (1, x, y) has an entry at y
use R;
(b, sol, mult) = lowerBound((x-1)^2, matrix{{y - x^2}}, 2);
assert near(recoverSolution sol, {1, 1});

-- the same in the quotient ring
S = R/ideal(y - x^2);
(b, sol) = lowerBound((x-1)^2, 2);
assert near(recoverSolution sol, {1, 1});

-- (x*y-1)^2 is minimal on the hyperbola x*y = 1: no point is determined,
-- and the message of a moment matrix of rank > 1 is printed
use R;
f = (x*y-1)^2;
(b, sol) = lowerBound(f, 4);
(err, out) = capture "pt = recoverSolution sol;";
assert(not err);
assert match("not rank one", out);

-- the variables occur with their squares: the point is found without that
-- message, also with a degree bound above the degree of f
f = (x-1)^2 + (y-2)^2;
(b, sol) = lowerBound(f, 4);
(err, out) = capture "pt = recoverSolution sol;";
assert(not err);
assert near(pt, {1, 2});
assert not match("not rank one", out);
