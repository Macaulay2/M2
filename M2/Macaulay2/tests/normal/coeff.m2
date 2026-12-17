R = ZZ [x, y, z, C, D]
foo = map(R^{{0}}, R^{{0}}, {{x^4*C^25-x^3*y*C^25}})
bar = (coefficients(foo,Variables => {C,D}))#1;
degrees bar
assert not isHomogeneous bar				    -- this worked in 0.9.97

R = QQ[a,b,c,d,e,f][x,y];
F = a*x^2+b*x*y+c*y^2
(M,C) = coefficients F
assert(
     last coefficients(F, Monomials=>M)
     == C)
(M,C) = coefficients(F, Variables=>{x,y,R_2})
assert(M == matrix{{a*x^2, x*y, y^2}})
assert(M * C == matrix{{F}})

G = d*x^2+e*x*y+f*y^2
FG = matrix"F;G"
mons1 = monomials FG
(M,C) = coefficients FG
mons = matrix"0,0,0,x2,xy,y2;x2,xy,y2,0,0,0"
assert(M == mons)
assert(mons1 == mons)
assert(M * C == FG)
assert(
     last coefficients(FG, Monomials=>mons1)
     == C)

R = ZZ[a..d]
m = matrix{{(a*b-1)*(c*d-d^3)}}
(M,C) = coefficients m
assert(M * C == m)
assert(monomials(m,Variables=>{a,b}) == matrix{{a*b, 1}})
assert(monomials(m,Variables=>c) == matrix{{c, 1}})
assert(monomials(m,Variables=>1) == matrix{{b, 1}})
assert(monomials(m,Variables=>(a,b)) == matrix{{a*b, 1}})
assert(monomials m == matrix{{a*b*d^3, a*b*c*d, d^3, c*d}})

S = R[x,y,z]
m = matrix{{(a+1)*(x+y)^2}}
m_(0,0)
-- y^2 is not among the requested monomials, so its term is dropped
assert(entries last coefficients(m, Variables => {x,y}, Monomials => matrix {{x^2, x*y, y}})
    == entries promote(matrix {{a+1}, {2*a+2}, {0}}, S))
assert(monomials m == matrix {{x^2, x*y, y^2}})
(M,C) = coefficients m
assert(M * C == m)
