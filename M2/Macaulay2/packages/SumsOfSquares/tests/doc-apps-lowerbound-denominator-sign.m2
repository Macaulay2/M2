-- lowerBound of a rational function whose denominator changes sign.
-- Doc node lowerBound: "f: a polynomial or a rational function", "bound: a
-- lower bound on f", "This method finds a lower bound for a polynomial or
-- rational function x |-> f(x)"; no condition on the denominator.  The
-- relaxation max t s.t. p - t q is SOS ([BPT13] section 3.2.2) is only valid
-- for q > 0 ([BPT13] assumes "q(x) is strictly positive", Exercise 3.56).
-- (x^2+1)/x, 1/x and (x^2+y^2+1)/(x-y) are unbounded below; for (x^2+1)/x
-- the certificate (x^2+1) - 2x = (x-1)^2 holds, but f(-1) = -2 < 2.
-- Expected: no number is returned as a lower bound (null, or an error, or a
-- documented restriction to positive denominators and a check).

lbOrNull = f -> (r := try lowerBound f else null; if r === null then null else r#0);

R = QQ[x];
f = (x^2 + 1)/x;
b = lbOrNull f;
print("lowerBound((x^2+1)/x) returned " | toString b | "; f(-1) = -2, f unbounded below");
assert(not instance(b, Number));

g = 1/x;
b = lbOrNull g;
print("lowerBound(1/x) returned " | toString b | "; 1/x is unbounded below");
assert(not instance(b, Number));

-- two variables: (x^2+y^2+1)/(x-y) is unbounded below (x - y -> 0 from
-- below), as is x/y
R = QQ[x,y];
b = lbOrNull((x^2 + y^2 + 1)/(x - y));
print("lowerBound((x^2+y^2+1)/(x-y)) returned " | toString b);
assert(not instance(b, Number));
