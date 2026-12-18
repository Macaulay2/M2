-- sosInIdeal keeps a basis of the multiples h_i * m of the generators.
-- Over RR it is the same basis as for the generators with the corresponding
-- rational coefficients: a dependent multiple gives dependent constraints in
-- the semidefinite program, on which CSDP's factorization of the system
-- matrix can fail.
debug SumsOfSquares
numIndependent = (h, D) -> (
    (H, m) := makeMultiples(h, D, isHomogeneous matrix{h});
    #independentPositions H)
-- the generators of the problem of checkSosInIdeal: the multiples of degree
-- at most 6 span a space of dimension 27 (42 multiples)
RQ = QQ[x,y,z];
RR3 = RR[x,y,z];
assert(numIndependent({RQ_0 - RQ_1, RQ_0 + RQ_2}, 6) == 27);
assert(numIndependent({RR3_0 - RR3_1, RR3_0 + RR3_2}, 6) == 27);
-- non-integer coefficients, and a third generator in the ideal of the others
hQ = {1/10*RQ_0 - 3/10*RQ_1, RQ_0 + 7/10*RQ_2};
hQ = append(hQ, hQ#0 + 1/2*hQ#1);
hR = {0.1*RR3_0 - 0.3*RR3_1, RR3_0 + 0.7*RR3_2};
hR = append(hR, hR#0 + 0.5*hR#1);
for D in {2, 4} do assert(numIndependent(hR, D) == numIndependent(hQ, D));
-- the third generator adds no multiples
assert(numIndependent(hR, 4) == numIndependent(drop(hR, -1), 4));
-- homogeneous generators of degree 2
SQ = QQ[x,y];
SR = RR[x,y];
assert(numIndependent({SR_0^2 - SR_1^2, SR_0*SR_1 - SR_1^2}, 6) == numIndependent({SQ_0^2 - SQ_1^2, SQ_0*SQ_1 - SQ_1^2}, 6));
