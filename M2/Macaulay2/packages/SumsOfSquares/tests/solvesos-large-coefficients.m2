-- Real input with large coefficients: the tolerances are relative to the
-- size of the data, so an SOS polynomial gets a Gram matrix.
R = RR[x,y];
for c in {1e6, 1e8} do (
    f := c * (x^2 + y^2 + 1)^2;
    sol := solveSOS f;
    assert(sol#GramMatrix =!= null);
    (mon, Q) := (sol#Monomials, sol#GramMatrix);
    assert(norm(f - (transpose mon * Q * mon)_(0,0)) < 1e-6 * c))
