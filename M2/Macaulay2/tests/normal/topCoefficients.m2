R = ZZ[x,y,z]
f = y^4*(3*z^3-z^2-1) - y^3*z^7 + y + z^12
assert(topCoefficients f == (y^4, 3*z^3-z^2-1))
assert(topCoefficients matrix{{f}} == (matrix{{y^4}}, matrix{{3*z^3-z^2-1}}))
assert(topCoefficients matrix{{f, x*y-1}} == (matrix{{y^4, x}}, matrix{{3*z^3-z^2-1, y}}))
assert(topCoefficients matrix{{x*y^4}, {x*z}} == (matrix{{x}}, matrix{{y^4},{z}}))
assert(topCoefficients 3_R == (1_R, 3_R))
assert(topCoefficients 0_R == (1_R, 0_R))
assert(topCoefficients matrix{{1_R}} == (matrix{{1_R}}, matrix{{1_R}}))
assert(topCoefficients(x*y-1) == (x,y))
assert(topCoefficients(x+3*x^2+5*x^3+7*x^4+19) == (x^4, 7_R))

A = ZZ[a,b]
B = A[c,d,e]
f = a*c^2-b*c
assert(topCoefficients f == (c^2, a))
g = sub(a^2*b+a*b, B)
assert(topCoefficients g == (a^2, b)) -- this is perhaps not completely expected behavior

A = ZZ/32003[a,b,c,d]/(a^2-b-1)
f = a*(b+c+d^2) - 3
topCoefficients f == (0,0) -- no, it should really treat it as a polynomial...
