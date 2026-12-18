-- idealFromCharacter(R, rho) with values of rho outside the coefficient field
-- of R.  A partial character takes values in the nonzero elements of a field
-- (node PartialCharacter), so no value may become 0.  Roots of unity outside
-- the coefficient field give the ideal in the extension of R by them, the
-- ring of the primes of ReturnPrimes; any other value is an error.
needsPackage "Cyclotomic";

-- the characters of a non-primary cellular ideal, with values +-ww_4
R = QQ[x,y];
I = ideal(x^2 + 1, y^2);
pcs = cellularBinomialIsPrimary(I, ReturnPChars => true);
P = cellularBinomialIsPrimary(I, ReturnPrimes => true);
J = apply(pcs, pc -> idealFromCharacter(R, pc));
T = ring P#0;
assert(ring J#0 === T and ring J#1 === T);
assert(J#0 != J#1);
-- the primes are the lattice ideals plus the nilpotent variable y
assert all(2, k -> J#k + ideal(T_1) == P#k);
-- the same characters in the ring of their values: no extension needed
assert(apply(pcs, pc -> idealFromCharacter(T, pc)) == J);

-- a root of unity from a smaller cyclotomic field
F4 = cyclotomicField 4;
F8 = cyclotomicField 8;
R8 = F8[x];
rho = new PartialCharacter from {"J" => {x}, "L" => matrix{{1}}, "c" => {cyclotomicRoot(F4, 1/4)}};
assert(ring idealFromCharacter(R8, rho) === R8);
assert(idealFromCharacter(R8, rho) == ideal(x - cyclotomicRoot(F8, 1/4)));

-- values that are not roots of unity, and values of another characteristic
S = QQ[x];
F = toField(QQ[t]/(t^2 - 2));
assert try (idealFromCharacter(S, new PartialCharacter from {"J" => {x}, "L" => matrix{{2}}, "c" => {t_F}}); false) else true;
assert try (idealFromCharacter(S, new PartialCharacter from {"J" => {x}, "L" => matrix{{1}}, "c" => {3_(ZZ/5)}}); false) else true;
assert try (idealFromCharacter(S, new PartialCharacter from {"J" => {x}, "L" => matrix{{1}}, "c" => {1 + cyclotomicRoot(F4, 1/4)}}); false) else true;

-- values in the coefficient field, given as integers, rationals or constants
assert(idealFromCharacter(S, new PartialCharacter from {"J" => {x}, "L" => matrix{{1}}, "c" => {3_S}}) == ideal(x - 3));
assert(idealFromCharacter(S, new PartialCharacter from {"J" => {x}, "L" => matrix{{1}}, "c" => {1/2}}) == ideal(x - 1/2));
S5 = ZZ/5[x];
assert(idealFromCharacter(S5, new PartialCharacter from {"J" => {x}, "L" => matrix{{2}}, "c" => {-1}}) == ideal(x^2 + 1));
assert(ring idealFromCharacter(S5, new PartialCharacter from {"J" => {x}, "L" => matrix{{2}}, "c" => {-1}}) === S5);
