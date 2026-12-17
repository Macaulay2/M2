-- A monomial in a free cover may have a coefficient other than one
-- or several terms when written in the ambient generators.
S = QQ[x,y,z]
assert(part(1,id_(module ideal(2*x))) == id_(QQ^1))
M = module ideal(x+y,z)
assert(part(2,id_M) == id_(QQ^5))
p = map(M,cover M,1)
scan(1..3,j -> (
    B := basis(j,M);
    C := basis(j,cover M);
    assert(B * sub(part(j,p),S) == p*C)))

-- These generators have the same leading monomial. The induced
-- maps on degree one must still compose to zero.
I = module ideal(x+y,x-y)
A = S^{-1}
B = A/((x+y)*A)
a = map(I,A,{{1},{0}})
b = map(B,I,{{0,1}})
assert(isWellDefined b and b*a == 0)
assert(part(1,id_I) == id_(QQ^2))
assert(part(1,b)*part(1,a) == 0)

R = S/(x^3+y^3+z^3)
N = dual module ideal(R_0+R_1,R_2)
assert(part(2,id_N) == id_(QQ^7))
assert(part(3,id_N) == id_(QQ^10))

-- A nonunit in the coefficient ring must not appear in the identity.
T = QQ[t]
U = T[x,y]
J = module ideal(t*x^2)
assert(part(2,id_J) == id_(part(2,J)))
