-- Parameters of a problem without parameters is null.
R = QQ[x,y];
assert((solveSOS(x^2 + y^2))#Parameters === null)
assert((solveSOS(x^2 + y^2, RoundTol => infinity))#Parameters === null)
R = RR[x,y];
assert((solveSOS(x^2 + y^2))#Parameters === null)
S = QQ[x,y]/ideal(x^2 + y^2 - 1);
assert((solveSOS(10 - x^2 - y, 2, RoundTol => infinity))#Parameters === null)
