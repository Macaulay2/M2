-- Number * SOSPoly: either an error at the multiplication (as Core gives for
-- 2.5*(x+1) in QQ[x]) or a result whose value is the product.
R = QQ[x];
s = sosPoly(R, {x+1}, {2});
r = try (2.5 * s) else null;
assert(r === null or (try (value r == 5/2 * value s) else false))
