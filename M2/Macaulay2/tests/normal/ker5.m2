R = QQ[x,y]/(x^2-y^3)
f = map(frac R, QQ[t_0..t_2], {x/1,y/1,x/y})
I = kernel f
assert isMember(t_0^2 - t_1^3, I)
J = trim I
assert isMember(t_0^2 - t_1^3, J)

clearAll
f = map(frac (QQ[r,s,t]), QQ[x,y,z], {(r-s)/t,(s-t)/r,(t-r)/s})
assert( kernel( f, SubringLimit => 1 ) == ideal(x*y*z+x+y+z) )
