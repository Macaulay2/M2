S = ZZ/32003[a..i]
assert(class a === S)
debug Core
-- now a has been clobbered, for some reason
assert(class a === S)
-- even a 'use' doesn't help:
use S
assert(class a === S)

load "Markov.m2"
R = markovRing(2,2,2,2)
p_(1,1,1,1)
gens R
use R
R_0
assert(p_(1,1,1,1) == R_0)

R=ZZ[a]
assert( toString a === "a" )
assert( toString a^2 === "a^2" )

clearAll
R = ZZ/101[x_0 .. x_10]
scan(11, i -> assert(index x_i == i))
assert( try (index x_11;false) else true )
R = ZZ/101[w,z,t,e]
assert( index w == 0 )
assert( index z == 1 )
assert( index t == 2 )
assert( index e == 3 )
