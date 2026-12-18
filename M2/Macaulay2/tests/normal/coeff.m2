R = ZZ [x, y, z, C, D]
foo = map(R^{{0}}, R^{{0}}, {{x^4*C^25-x^3*y*C^25}})
bar = (coefficients(foo,Variables => {C,D}))#1;
degrees bar
assert not isHomogeneous bar				    -- this worked in 0.9.97

-- All outer variables give entries in the immediate coefficient ring.
A = QQ[a,b,c];
S = A[x,y];
f = a*x^2+b*x*y+c*y^2;
(M,C) = coefficients f;
assert(ring M === S and ring C === A);
assert(entries C == {{a},{b},{c}});
assert(last coefficients(f,Variables=>{y,x}) === C);
assert(last coefficients(f,Monomials=>M) === C);
(M',C') = coefficients(f,Monomials=>{y^2,x^2,1});
assert(entries M' == {{y^2,x^2,1_S}} and entries C' == {{c},{a},{0_A}});

-- Partial extraction keeps the ambient ring, even when the entries could lift.
assert(ring last coefficients(a*x,Variables=>x) === S);
assert(entries last coefficients(a*x,Variables=>x,CoefficientRing=>A) == {{a}});
(N,D) = coefficients(f,Variables=>{x});
assert(ring D === S and entries D == {{a_S},{b*y},{c*y^2}} and N*D === matrix f);
assert try (coefficients(f,Variables=>x,CoefficientRing=>A); false) else true;
assert try (coefficients(f,CoefficientRing=>QQ); false) else true;
C0 = last coefficients(0_S);
assert(ring C0 === A and numRows C0 == 0 and numColumns C0 == 1);

-- Reject a monomial in an unselected variable (#2490), not its coefficient.
R = QQ[u];
T = R[v];
g = u+v;
assert try (coefficients(g,Monomials=>{u,v}); false) else true;
assert try (coefficients(g,Variables=>{u}); false) else true;
assert try (monomials(g,Variables=>{u}); false) else true;
assert try (coefficients(g,Monomials=>{2*v}); false) else true;
assert try (coefficients(g,Monomials=>{v+1}); false) else true;
assert try (coefficients(g,Monomials=>{v,v}); false) else true;
assert try (coefficients(g,Variables=>{v,v}); false) else true;
assert(entries last coefficients(g,Monomials=>{1,v}) == {{u},{1_R}});
assert(coefficients(g,Variables=>1) === coefficients(g,Variables=>{u_T}));
(L,H) = coefficients(g,Variables=>{u_T,v},Monomials=>{u_T,v});
assert(ring H === T and L*H === matrix g);

-- Exact reconstruction of a nonzero-degree map in same-ring mode.
U = QQ[z];
F = map(U^1,U^{-1},{{z^2}},Degree=>{1});
(P,Q) = coefficients(F,CoefficientRing=>U);
assert(target P === target F and target Q === source P and source Q === source F);
assert(isHomogeneous Q and degree Q == {1} and degree(P*Q) == degree F and P*Q === F);
F = matrix {{z^2,z},{z^2,0_U}};
(P,Q) = coefficients(F,Monomials=>monomials F,CoefficientRing=>U);
assert(P*Q === F);
assert(ring content(z+1,z) === U);

-- Quotients retain their current default; coefficients in a quotient base can lift.
V = U/z^2;
assert(ring last coefficients(1_V+V_0) === V);
W = V[w];
assert(ring last coefficients(V_0*w) === V);
