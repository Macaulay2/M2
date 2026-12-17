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

clearAll
numgens ZZ
numgens GF(9)
A = ZZ[a,b,c]
numgens A
B = A/a
numgens B
C = A[x,y]
numgens C  -- 2
use A
D = C/(x-y^2, y-b*c)
numgens D
--status: somebody should fix this! [dan]
minPres D -- error, perhaps it wants to use R.FlatMonoid instead of R.monoid here???
K = frac A
numgens K

end
-- Local Variables:
-- compile-command: "make -C $M2BUILDDIR/Macaulay2/packages/Macaulay2Doc/test gens.out"
-- End:
