-- A positive denominator that is not a sum of squares is certified by
-- (1 + x_1^2 + ... + x_n^2) q SOS, so that the relaxation p - t q is used,
-- not the fallback p q - t q^2.  m + 1 (m the dehomogenised Motzkin form) is
-- positive but not SOS; (1+x^2+y^2)(m+1) is SOS (dehomogenise
-- (x^2+y^2+z^2) M SOS).  The infimum of (x^2+y^2)/(m+1) is 0.
R = QQ[x,y];
m = library("Motzkin", {x, y, 1_R});
assert((solveSOS(m + 1))#GramMatrix === null)
(b, sol) = lowerBound((x^2 + y^2)/(m + 1));
assert(b == 0 and ring b === QQ)
-- with an equation: the same certificate modulo h (here x = y), infimum 0
(b', sol', mult') = lowerBound((x^2 + y^2)/(m + 1), matrix{{x - y}}, 6);
assert(b' =!= null and b' <= 0 and b' >= -2^-3)
-- M + 1 (M the Motzkin form) and (1 + |x|^2)(M + 1) are not SOS,
-- |x|^2 (M + 1) is (numerically): a bound (real, since the certificate of the
-- denominator is real)
R = QQ[x,y,z];
M = library("Motzkin", R);
(b, sol) = lowerBound((x^2 + y^2 + z^2)/(M + 1));
assert(b =!= null and b <= 0 and b > -1e-6)
