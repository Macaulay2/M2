-- Doc of solveSOS(RingElement,ZZ): "If a degree bound D is given, the method
-- will use the vector of monomials of degree at most D/2."  For a
-- homogeneous f and D > deg f the monomials of lower degree are needed:
--   R = QQ[x,y]; solveSOS(x^2+y^2, 4)
--   solveSOS(2x^4+5y^4-2x^2y^2+2x^3y, 6)
-- are SOS with the monomials of degree <= D/2 (e.g. Q = diag(0,1,1,0,0,0) on
-- 1,x,y,x^2,xy,y^2), not with those of degree exactly D/2.
-- Asserted here: a valid certificate for these inputs.
setRandomSeed 0;  -- fixed seed for anything random in the solver path
R = QQ[x,y];
for p in {(x^2 + y^2, 4), (2*x^4+5*y^4-2*x^2*y^2+2*x^3*y, 6), (x^2*y^2, 6)} do (
    f := p#0;
    sol := solveSOS(f, p#1);
    assert(sol#GramMatrix =!= null);
    assert(sol#Status == "SDP solved, primal-dual feasible");
    assert all(flatten entries sol#Monomials, m -> first degree m <= (p#1)//2);
    s := sosPoly sol;
    assert(if ring sol#GramMatrix === QQ then value s == f
           else clean(1e-6, value s - sub(f, ring s)) == 0);
    );
