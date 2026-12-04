-- The empty SOSPoly (0*s): value is 0 in the ring, and sub works.
R = QQ[x];
s = sosPoly(R, {x}, {1});
z = 0 * s;
assert(value z === 0_R)
S = QQ[x,y];
assert(value sub(z, S) === 0_S)
assert(z == 0_R and z + s == s)
