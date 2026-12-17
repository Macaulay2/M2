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
coefficients(F, Variables=>{x,y,R_2})

R = QQ[a,b,c,d,e,f][x,y];
F = a*x^2+b*x*y+c*y^2
G = d*x^2+e*x*y+f*y^2
FG = matrix"F;G"
mons1 = monomials FG
(M,C) = coefficients FG -- error at the moment BUG
mons = matrix"0,0,0,x2,xy,y2;x2,xy,y2,0,0,0"
assert(M == mons)
assert(
     last coefficients(FG, Monomials=>mons1)
     == C)
coefficients(F, Variables=>{x,y,R_2})

R = ZZ[a..d]
m = matrix{{(a*b-1)*(c*d-d^3)}}
coefficients m
oo_0 * oo_1 == m
monomials(m,Variables=>{a,b})
monomials(m,Variables=>c)
monomials(m,Variables=>1)
monomials(m,Variables=>(a,b))
monomials m

S = R[x,y,z]
m = matrix{{(a+1)*(x+y)^2}}
m_(0,0)
coefficients(m, Variables => {x,y}, Monomials => matrix {{x^2, x*y, y}})
monomials m
coefficients m
