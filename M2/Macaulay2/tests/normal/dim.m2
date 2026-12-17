R=QQ[x]/ideal(x^2)
q=ideal(x)
G=associatedGradedRing q
dim G
assert( dim G == 0 )

S=QQ[x,y,z,s]
k=intersect(ideal(x^3, z^2), ideal(y^4, s^2), ideal(x+z, y-z))
R=S/k
q=ideal(x-s+y, s+z)
radical q
G=associatedGradedRing q
assert( dim G == 2 )

R = ZZ/101[x,y,z]
I = ideal(x,y)
assert( 1 == dim I )
assert( 2 == codim I )

clearAll
R = ZZ/101[a..f]
assert( dim image matrix {{a,b}} == 6 )
assert( dim coker matrix {{a,b}} == 4 )
assert( dim coker matrix {{a-1,b-c^2}} == 4 )
assert( dim ideal (a,b) == 4 )
assert( codim ideal (a,b) == 2 )
assert( dim R == 6 )
assert( dim (R/a) == 5 )
