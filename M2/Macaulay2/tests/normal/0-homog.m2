-- fixed: 4/25/2010

assert( 97^2 < (options GF).SizeLimit )
k = GF 97^2
assert isHomogeneous matrix 1_k
assert( 101^2 > (options GF).SizeLimit )
k = GF 101^2
-- tell Dimitri Markouchevitch <Dimitri.Markouchevitch@math.univ-lille1.fr> when this works:
assert isHomogeneous matrix 1_k				  -- error, unexplained

R = QQ[x, y, z]/(-z^9+x*y^2)
S = R [w_0, w_1, w_2, Degrees => {{1, 1}, {1, 1}, {1, 1}}, Heft => {0, 1}]
I = ideal(z*w_1-y*w_2,z*w_0-x*w_2,y*w_0-x*w_1,x*y*w_1-z^8*w_2,x*w_1^2-z^7*w_2^2,w_0*w_1^2-z^6*w_2^3)
C = res(I, LengthLimit => 4)						    -- used to crash (without LengthLimit given too).
-- scan(0 .. 4,  { 1, 6, 11, 19, 20 }, (i,r) -> assert( numgens C_i == r ))
-- with resolution code introduced in version M2 1.26.05, the Betti numbers come out bit nicer:
scan(0 .. 4,  { 1, 6, 11, 12, 12 }, (i,r) -> assert( numgens C_i == r ))

kk = ZZ/101
kk[x, DegreeRank=>0]
f = x^2-1
assert isHomogeneous f

assert isHomogeneous (ZZ/7)
assert isHomogeneous (ZZ/7[x])
assert not isHomogeneous (ZZ/7[x]/(x^2-1))
assert isHomogeneous ZZ
A = QQ[a,b,c]
B = A[x,y]
assert isHomogeneous B
-- a*x has degree {1,1} but y has degree {1,0}
assert not isHomogeneous ideal(a*x+y,y^3-b*x^2*y)
