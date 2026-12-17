clearAll
setRandomSeed 0
p=10007,kk=ZZ/p
R=kk[x_0..x_2]
I=ideal(random(4,R));
time randomKRationalPoint(I)
R=kk[x_0..x_4]
I=minors(3,random(R^5,R^{3:-1}));
codim I
time pt = randomKRationalPoint(I)
-- The following is the answer given the above random seed.
ans = ideal(x_3+74*x_4,x_2+2336*x_4,x_1-4536*x_4,x_0-4976*x_4)
assert(pt == ans)
