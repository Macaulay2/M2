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
leadCoefficient F
norm F
norm(infinity,F)
size F

printingPrecision = 6
M = random(RR_200^10,RR_200^10)
.5 * clean(.5,M)
clean(.995,M)
norm M

R = CC[x]
M = random(R^10,R^10)
norm M
apply(flatten entries M, leadCoefficient)

-- from git issue #56
A = mutableMatrix({{1_RR}}, Dense=>true)
clean(0.1,A) -- works fine
A = mutableMatrix({{1_RR}}, Dense=>false)
assert try (clean(0.1,A);false) else true  -- not yet implemented.
