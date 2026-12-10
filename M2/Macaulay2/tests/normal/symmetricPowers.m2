R = ZZ/101[a..d]
m = symmetricPower(2,vars R)
assert( m === matrix {{a^2, a*b, a*c, a*d, b^2, b*c, b*d, c^2, c*d, d^2}} )
assert( isHomogeneous m )
R = ZZ/101[a,b]
M = symmetricPower(2,image vars R)
assert( M == cokernel map(R^{3:-2},R^{2:-3},{{-b, 0}, {a, -b}, {0, a}}) )
assert( isHomogeneous M )
M = symmetricPower(3,image vars R)
assert( M == cokernel map(R^{{-3},{-3},{-3},{-3}},R^{{-4},{-4},{-4}},{{-b, 0, 0}, {a, -b, 0}, {0, a, -b}, {0, 0, a}}) )
assert( isHomogeneous M )

-- Symmetric powers of maps use the relations and gradings of both endpoints.
R = QQ[x,y]
K = R^1/ideal x
q = map(K,R^2,{{1,1}})
T = symmetricPower(2,K)
h = symmetricPower(2,q)
assert(T == K and target h === T and source h === symmetricPower(2,R^2))
assert(isWellDefined h and h == map(T,source h,{{1,1,1}}))
f = map(K,K,{{y}},Degree => {1})
g = symmetricPower(2,f)
assert(source g === T and target g === T and degree g == {2})
assert(g == y^2*id_T and g*h == symmetricPower(2,f*q))
assert(symmetricPower(2,0*f) == 0 and degree symmetricPower(2,0*f) == {2})
assert(symmetricPower(1,f) === f and symmetricPower(0,f) == id_(R^1))

-- In characteristic two a square has no cross term, but a mixed product does.
F = (ZZ/2)^2
f = map(F,F,{{1,1},{0,1}})
g = symmetricPower(2,f)
assert(entries g == {{1,1,1},{0,1,0},{0,0,1}} and g*g == id_(target g))

-- A nonunit integer relation survives in the power module and its maps.
K = cokernel matrix{{6_ZZ}}
T = symmetricPower(2,K)
g = symmetricPower(2,2*id_K)
assert(T == K and source g === T and target g === T)
assert(isWellDefined g and g == 4*id_T and g != 0)
