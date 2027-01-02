-- check the documentation of diff(Matrix,Matrix)

R = ZZ[a..d]
m = matrix {{a,b},{c,d}}
n = matrix {{a*b*c*d, a+b+c+d}, {a^2+b^2+c^2+d^2, a^3+b^3+c^3+d^3}}
h = diff(m,n)
F = target m
P = source m
G = target n
Q = source n
f = rank F
p = rank P
g = rank G
q = rank Q

scan(f, i ->
scan(g, j ->
scan(p, k ->
scan(q, l -> (
     -- << "diff(m_(i,k),n_(j,l)) = " << diff(m_(i,k),n_(j,l)) << endl;
     -- << "h_(g*i+j,q*k+l)       = " << h_(g*i+j,q*k+l) << endl;
     assert( diff(m_(i,k),n_(j,l)) == h_(g*i+j,q*k+l) )
)))))

R = ZZ/101[x]
m = matrix{{x}}
source m

R = ZZ[x]
m = random(R^2,R^{-1,-2,-3,-4,-5})
F = target m
f = rank F
P = source m
p = rank P
n = random(R^3,R^{-6,-7,-8,-9})
G = target n
g = rank G
Q = source n
q = rank Q
h = contract(m,n)
assert( source h === dual P ** Q )
assert( target h === dual F ** G )
scan(f, i -> scan(g, j -> scan(p, k -> scan(q, l -> assert( h_(g*i+j,q*k+l) === contract(m_(i,k),n_(j,l)))))))

R = ZZ[x]
m = random(R^2,R^{-6,-7,-8,-9})
F = target m
f = rank F
P = source m
p = rank P
n = random(R^3,R^{-1,-2,-3,-4,-5})
G = target n
g = rank G
Q = source n
q = rank Q
h = contract'(m,n)
assert( source h === P ** dual Q )
assert( target h === F ** dual G )
scan(f, i -> scan(g, j -> scan(p, k -> scan(q, l -> assert( h_(g*i+j,q*k+l) === contract(n_(j,l),m_(i,k)))))))

R = ZZ[x]
m = random(R^2,R^{-6,-7,-8,-9})
F = target m
f = rank F
P = source m
p = rank P
n = random(R^3,R^{-1,-2,-3,-4,-5})
G = target n
g = rank G
Q = source n
q = rank Q
h = diff'(m,n)
assert( source h === P ** dual Q )
assert( target h === F ** dual G )
scan(f, i -> scan(g, j -> scan(p, k -> scan(q, l -> assert( h_(g*i+j,q*k+l) === diff(n_(j,l),m_(i,k)))))))

R = ZZ[x]
m = random(R^2,R^{-1,-2,-3,-4,-5})
F = target m
f = rank F
P = source m
p = rank P
n = random(R^3,R^{-6,-7,-8,-9})
G = target n
g = rank G
Q = source n
q = rank Q
h = diff(m,n)
assert( source h === dual P ** Q )
assert( target h === dual F ** G )
scan(f, i -> scan(g, j -> scan(p, k -> scan(q, l -> assert( h_(g*i+j,q*k+l) === diff(m_(i,k),n_(j,l)))))))

end
-- Local Variables:
-- compile-command: "make -C $M2BUILDDIR/Macaulay2/packages/Macaulay2Doc/test diff.out"
-- End:
