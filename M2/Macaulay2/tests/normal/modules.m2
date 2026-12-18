-- equality of modules
S = QQ[x,y,z]/z^2
assert(S^{-1,1} != S^{1,-1})
assert(0 * S^1 == 0 * S^{2})
assert(0 * S^1 == 0 * S^{1,1})
assert(0 * S^1 != subquotient(matrix"x", matrix"x"))
assert(0 * S^1 != subquotient(matrix{{0_S}}, matrix"x"))
assert(image id_(S^1) == S^1)
assert(image matrix"x" != S^{-1})
assert(image matrix"x,y" != image matrix"x")
assert(image matrix"x,y" == image matrix"y,x")
assert(coker matrix"x,y" != coker matrix"x")
assert(coker matrix"x,y" == coker matrix"y,x")
assert(subquotient(matrix"x,y", matrix"x2,y") != subquotient(matrix"x", matrix"x2"))
assert(subquotient(matrix"x,y", matrix"x2,y") == subquotient(matrix"x", matrix"x2,y"))
assert(subquotient(matrix"x,y", matrix"x2,y") != subquotient(matrix"z2", matrix"x2,y"))
assert(subquotient(matrix"x,y", matrix"z2") == image matrix"x,y")
assert(subquotient(id_(S^1), matrix"x,y")   == coker matrix"x,y")

R = ZZ/101[a,b,c]
M = cokernel matrix {{a,b^2,c^3}}
N = image M_{0}
assert( M == N )

clearAll
R=ZZ/101[a..f]
assert( degrees( R^{1} ++ R^{2} ) == {{-1}, {-2}} )
assert( degrees (R^{1,2} ** R^{3,5}) == {{-4}, {-6}, {-5}, {-7}} )
assert( numgens R^6 == 6 )
assert( rank R^6 == 6 )
f = vars R
M = cokernel (transpose f * f)
assert ( rank M == 5 )
assert ( rank kernel f == 5 )
assert ( rank cokernel f == 0 )
assert(R^{0,0} == R^2)
assert(R^{0,0} != R^{0,1})

R = ZZ[x]
M = image map(R^2,,{{2},{0}})
f = coverMap M
assert isSurjective f
assert ( cokernel f == 0 )
-- now check it over ZZ, too!
M = image matrix {{2},{0}}
f = coverMap M
assert isSurjective f
assert ( cokernel f == 0 )
