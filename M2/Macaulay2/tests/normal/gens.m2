R = QQ[x,y,z]
m = ideal vars R
M = m^2 / m^3
M_{2,3}

-- gens of rings

k = GF 25
A = k[x,y]
assert( # gens(A) == 2 )
assert( # gens(A,CoefficientRing=>ZZ) == 3 )
assert( # gens(A,CoefficientRing=>ZZ/5) == 3 )

A = ZZ[a..d]
B = A[r,s,t]
C = B[x,y,z]
assert(coefficientRing C === B)
assert(numgens C == 3)
assert(#gens(C, CoefficientRing => ZZ) == 10)

clearAll
assert(numgens ZZ == 0)
assert(numgens GF(9) == 1)
A = ZZ[a,b,c]
assert(numgens A == 3)
B = A/a
assert(numgens B == 3)
C = A[x,y]
assert(numgens C == 2)
use A
D = C/(x-y^2, y-b*c)
assert(numgens D == 2)
-- x and y are eliminated, leaving ZZ[a,b,c]
P = minPres D
assert(numgens P == 3 and ideal P == 0)
K = frac A
assert(numgens K == 3)

end
-- Local Variables:
-- compile-command: "make -C $M2BUILDDIR/Macaulay2/packages/Macaulay2Doc/test gens.out"
-- End:
