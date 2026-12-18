clearAll
setRandomSeed 0
p=10007,kk=ZZ/p
R=kk[x_0..x_2]
I=ideal(random(4,R));
time pt = randomKRationalPoint(I)
assert(degree pt == 1 and codim pt == 2 and isSubset(I, pt))
R=kk[x_0..x_4]
I=minors(3,random(R^5,R^{3:-1}));
assert(codim I == 3)
time pt = randomKRationalPoint(I)
-- The following is the answer given the above random seed.
ans = ideal(x_3+74*x_4,x_2+2336*x_4,x_1-4536*x_4,x_0-4976*x_4)
assert(pt == ans)
