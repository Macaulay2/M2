-- recoverSolution when a variable occurs in the monomial vector without
-- being one of its entries.  For f = (y-1)^2 + (x*y-y)^2 the monomials of
-- the Newton polytope are 1, x*y, y: the point has a value for y only, and
-- a message names x.
R = QQ[x,y];
f = (y-1)^2 + (x*y-y)^2;
(b, sol) = lowerBound f;
assert(flatten entries sol#Monomials == {1_R, x*y, y});
(err, out) = capture "pt = recoverSolution sol;";
assert(not err);
assert(#pt == 1 and pt#0#0 == y and abs(pt#0#1 - 1) < 1e-2);
assert match("Variables not in the monomial vector \\(no value returned\\): x", out);

-- every variable is an entry: no such message
(b, sol) = lowerBound((x-1)^2 + (y-2)^2);
(err, out) = capture "pt = recoverSolution sol;";
assert(not err and #pt == 2);
assert not match("Variables not in the monomial vector", out);
