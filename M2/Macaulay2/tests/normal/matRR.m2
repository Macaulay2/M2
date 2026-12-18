matrix{{1.0,3.2}}
matrix(RR,{{1.2}})
matrix(CC,{{1.2}})
matrix{{1.0+ii,3.2+.3*ii}}


-- issue #2405
f = matrix{{1.3, 1.4}, {1.1, 1.5}, {.3, .6}}
M = image f
assert(M == M)
assert(M == image f)

R = RR_100[x,y]
F = x+.01*y^2
G = clean(.001,F^3) - (.03p200*x^2*y^2+x^3)
assert(clean(.001,G) == 0)
assert(leadCoefficient F == .01)
assert(norm F == 1)
assert(norm(infinity,F) == 1)
assert(size F == 2)

printingPrecision = 6
M = random(RR_200^10,RR_200^10)
assert all(flatten entries clean(.5,M), e -> e == 0 or abs e >= .5)
assert(norm(.5 * clean(.5,M)) <= .5)
assert(norm M <= 1)

R = CC[x]
M = random(R^10,R^10)
assert(norm M == max apply(flatten entries M, e -> abs leadCoefficient e))

-- from git issue #56
A = mutableMatrix({{1_RR}}, Dense=>true)
clean(0.1,A) -- works fine
A = mutableMatrix({{1_RR}}, Dense=>false)
assert try (clean(0.1,A);false) else true  -- not yet implemented.
