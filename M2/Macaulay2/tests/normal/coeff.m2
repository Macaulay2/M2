R = ZZ [x, y, z, C, D]
foo = map(R^{{0}}, R^{{0}}, {{x^4*C^25-x^3*y*C^25}})
bar = (coefficients(foo,Variables => {C,D}))#1;
degrees bar
assert not isHomogeneous bar				    -- this worked in 0.9.97

-- Same-degree monomials in different components. Neither the order of
-- automatically extracted columns nor the order requested for a subset
-- should depend on the placement of exponent vectors in the hash table.
R = (ZZ/101)[x,y,z,w]
F = matrix{{x^2*z + x*y*w, x^2*w + y^2*z},{x^2*w + x*y*z, x^2*z}}
(B,C) = coefficients(F,Variables=>{x,y})
assert(B*C == F)
assert(B == monomials(F,Variables=>{x,y}))
assert(B == matrix{{0_R,0,x^2,x*y,y^2},{x^2,x*y,0,0,0}})
P = matrix{{0_R,y^2,x*y,x^2},{x^2,0,0,0}}
(Q,D) = coefficients(F,Variables=>{x,y},Monomials=>P)
assert(Q == P)
assert(D == map(source Q,source F,{{w,z},{0,z},{w,0},{z,w}}))

-- These are distinct monomials with the same exponent-table hash.
-- Both must survive, with coefficients in the requested order.
R = (ZZ/101)[a..g]
u = a^2*e^4
v = c*f^4*g
H = matrix{{u + 2*v, v - u}}
assert(numcols monomials H == 2)
P = matrix{{v,u}}
(B,C) = coefficients(H, Monomials => P)
assert(B == P and B*C == H)
assert(C == map(source B, source H, {{2,1},{1,-1}}))

-- Many terms in one degree force several index and block-directory
-- expansions. Check repeated terms and a supplied basis in reverse order.
R = (ZZ/101)[x,y];
P = matrix {apply(257, i -> x^i*y^(256-i))};
Q = P_(reverse toList(0..256));
F = P + 2*Q;
(B,C) = coefficients(F, Monomials => Q);
assert(B == Q and B*C == F)
assert(C == (id_(source Q))_(reverse toList(0..256)) + 2*id_(source Q))
(B,C) = coefficients F;
assert(numcols B == 257 and B == monomials F and B*C == F)
