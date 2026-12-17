R = ZZ/101[x,y,z]
S = R/(y * (z^2 - x^2 - y*z))
T = singularLocus S
comp = decompose ideal presentation T
use R
assert( 
     comp == { ideal(y,x-z), ideal(y,x+z) } 
     or
     comp == { ideal(y,x+z), ideal(y,x-z) } 
     )

R=ZZ/101[x,y,z]
assert( dim singularLocus ideal {y^2*z - x*(x - z)*(x + z) } === 0 )
assert( dim singularLocus ideal {y^2*z - x*(x - z)*(x - z) } === 1 )
S = ZZ/103[a..d]
assert( dim singularLocus ideal { a^2 + b^2 + c^2 + d^2, a^2 + b^2 + 3*c^2 + 2*d^2 } === 1 )
assert( dim singularLocus ideal { a^2 + b^2 + c^2 + d^2, a^2 + 5*b^2 + 3*c^2 + 2*d^2 } === 0 )

end
-- Local Variables:
-- compile-command: "make -C $M2BUILDDIR/Macaulay2/packages/Macaulay2Doc/test singular.out"
-- End:
