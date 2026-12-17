M = ZZ^6
N = directSum {M}
P = directSum {M}
assert( M === N )					    -- changed this test, Jan 15, 2004
assert( N === P )
assert( directSum{M,N} === directSum{M,N} )

assert isDirectSum (QQ^1 ++ QQ^2)
assert not isDirectSum QQ^3

assert( (     M = ZZ^2 ++ ZZ^3) === ZZ^5 );
assert( (     formation M) === new FunctionApplication from {directSum,(ZZ^2,ZZ^3)} );
assert( (     M = directSum(ZZ^2, ZZ^3, ZZ^4)) === ZZ^9 );
assert( (     formation M) === new FunctionApplication from {directSum,(ZZ^2,ZZ^3,ZZ^4)} );
assert( (     M = ZZ^2 ** ZZ^3) === ZZ^6 );
assert( (     formation M) === new FunctionApplication from {tensor,(ZZ^2,ZZ^3)} );

end
-- Local Variables:
-- compile-command: "make -C $M2BUILDDIR/Macaulay2/packages/Macaulay2Doc/test direct.out"
-- End:
