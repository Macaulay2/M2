-- recoverSolution on the rank one moment matrix of the origin.
-- Doc node recoverSolution: "checking if the moment matrix is rank one.  In
-- this case it factorizes the matrix and returns the defining vector."
-- X = | 1 0 0 ; 0 0 0 ; 0 0 0 | on (1, x, y) is positive semidefinite, rank
-- one, the moment matrix of the point (0,0); also 2*X, X over QQ, and the
-- monomials (1, x, x^2).
-- Expected: {x => 0, y => 0}.

R = RR[x,y];
mon = matrix {{1},{x},{y}};
X = matrix(RR, {{1,0,0},{0,0,0},{0,0,0}});
pt = try recoverSolution(mon, X) else "error";
print("recovered " | toString pt);
assert(instance(pt, List));
assert(all(pt, o -> abs(o#1) < 1e-9));
