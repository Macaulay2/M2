s = (x,y) -> if y =!= 0 then (
     --<< "x = " << x << endl;
     --<< "y = " << y << endl;
     q := x // y;
     r := x % y;
     if not ( q*y + r == x and 0 <= r and r < abs y )
     then (
	  stderr << "--------------------------------------------" << endl;
	  stderr << "x = " << x << endl;
	  stderr << "y = " << y << endl;
	  stderr << "q = x//y = " << q << endl;
	  stderr << "r = x%y  = " << r << endl;
	  stderr << "q*y+r  = " << q*y+r << endl;
	  );
     assert( q*y + r == x );
     assert( 0 <= r );
     assert( r < abs y );
     )
t = (m,n) -> (
     s(m,n);
     s(m*n+1,n);
     s(m*n-1,n);
     )
u = (m,n) -> (
     t(m,n);
     t(m,-n);
     t(-m,n);
     t(-m,-n);
     )
r = (m,n) -> (
     u(m-1,n);
     u(m,n);
     u(m+1,n);
     )
v = (m,n) -> (
     r(m,n-1);
     r(m,n);
     r(m,n+1);
     )
w = (m,n) -> (
     v(m,n);
     v(n,m);
     )
x = (m,n) -> (
     w(m,n);
     w(2*m,n);
     w(m,2*n);
     w(2*m,2*n);
     )     
y = (m,n) -> (
     x(m,n);
     x(m*m,n);
     x(m,n*n);
     x(m*m,n*n);
     )
y(0,123)
y(0,123456)
y(0,12372034958723094857)
y(0, 2^15)
y(0, 2^31)
y(0, 2^63)
y(12,340)
y(12,234523423984289734)
y(123572093845,23348572034957820348523)
y(123572093845,2334857203495782034852339845739485)
y(5239405728934572435, 2^15)
y(5239405728934572435, 2^31)
y(5239405728934572435, 2^63)
y(1234567, 2^15)
y(1234567, 2^31)
y(1234567, 2^63)
y(123, 2^15)
y(123, 2^31)
y(123, 2^63)

assert( powermod(5,(3331333-1)*20000,3331333) == 1 )
assert try powermod(2, -1, 4) else true -- used to crash M2

for b from 2 to 62 do assert(changeBase("10101", b, b) == "10101")
assert(changeBase("0xdeadbeef", 0) == 0xdeadbeef)

assert(powermod(sqrt(5, 41), 2, 41) == 5)

-- Testing the Legendre symbol
assert(legendreSymbol(4,7) == 1);
assert(legendreSymbol(5,7) == -1);
assert(legendreSymbol(14,7) == 0);
assert(legendreSymbol(3, 2) == 1)
assert(legendreSymbol(4, 2) == 0)
-- Shouldn't work if the second argument isn't prime
assert try (legendreSymbol(2, 15); false) else true

assert( nextPrime(-10) == 2)
assert( nextPrime 100 == 101)
assert( nextPrime 1000 == 1009)

setRandomSeed("getPrimeOfUnity")
(p,r)=getPrimeWithRootOfUnity(2,3,Range=>(10^3,10^4))
assert( (p,r)==(3511,-1)) -- works if the random number generator is not unchanged
(p,r)=getPrimeWithRootOfUnity(15,20)
assert((p,r)==(18181,21))
(p,r)=getPrimeWithRootOfUnity(12,2,Range=>(100,200))
assert(r^12%p==1 and r^6%p !=1 and r^4%p != 1)

assert not isPseudoprime(101*1617839547365369353)
assert not isPseudoprime(18158848484363*1617839547365369353)
assert isPseudoprime 1617839547365369353

assert (not isPrime 1333333)
assert (not isPrime 3133333)
assert (not isPrime 3313333)
assert ( isPrime 3331333)
assert ( isPrime 3333133)
assert ( isPrime 3333313)
assert ( isPrime 3333331)

end
-- Local Variables:
-- compile-command: "make -C $M2BUILDDIR/Macaulay2/packages/Macaulay2Doc/test integer.out"
-- End:
