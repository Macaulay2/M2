R = QQ[x]
f = n -> image x^n
g = (m,n) -> f m / f n

h = inducedMap(f 1 / f 4, f 2 / f 5, Verify => true)
assert (target h == f 1 / f 4)
assert (source h == f 2 / f 5)
assert (coker h == f 1 / f 2)
assert isHomogeneous h

h = inducedMap(f 1 / f 11, f 2 / f 13, matrix {{x^2}}, Verify => true)
assert (coker h == f 1 / f 4)

h = inducedMap(f 1, f 2, Verify => true)
assert (target h == f 1)
assert (source h == f 2)
assert (coker h == f 1 / f 2)
assert isHomogeneous h

h = inducedMap(R^1 / f 4, R^1 / f 5, Verify => true)
assert (coker h == 0)
assert isHomogeneous h

R = QQ[x,y]
M = subquotient(matrix{{x}}, matrix{{x-y}})
G = gb(M,ChangeMatrix=>true)
e = matrix {{y}}
k = e // G
assert( k == 1 )
assert(target k == cover M)
assert( e % G == 0 )
M' = subquotient(matrix{{y}}, matrix{{x-y}})
assert ( M == M' )
N = image e
f' = inducedMap(M',N,id_(R^1))
g = map(M,N,1)
assert isWellDefined g
assert ( f' == g )
f = inducedMap(M,N,id_(R^1))
assert ( f == f' )

R = ZZ/101[a..d]
A = image matrix {{a}}
B = image matrix {{b}}
f = inducedMap((A+B)/A, B/intersect(A,B))
assert isIsomorphism f
g = f^-1
assert( f^-1 === g )			  -- check caching of inverses
assert( f*g == 1 )
assert( g*f == 1 )
assert isWellDefined f
assert isWellDefined g
assert not isWellDefined inducedMap(R^1,cokernel matrix {{a}},Verify => false)

R = ZZ/101[a..d]
F = R^3
H = subquotient(F_{1,2}, F_{2})
f = map(H,cover H,id_(cover H))
assert( cokernel f == 0 )
assert( kernel f == image R^2_{1} )
assert( isWellDefined f )
assert( isSurjective f )
assert( not isInjective f )
