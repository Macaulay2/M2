-- doc-core-printed-roundtol.m2 -- the examples of the documentation nodes
-- RoundTol and "coefficient field", and of [JSAG] sec. 4.
-- Self-contained; assumes SumsOfSquares is loaded.
setRandomSeed 0;  -- fixed seed for anything random in the solver path

-- RoundTol node (with lowerBound, as in the documentation)
R = QQ[x,z];
f = x^4+x^2+z^6-3*x^2*z^2;
(bound,sol) = lowerBound (f,RoundTol=>4);
-- exact, at least -3/16, at most the optimum -729/4096 of the relaxation
assert(ring bound === QQ and bound >= -3/16 and bound <= -729/4096);
(bound,sol) = lowerBound (f,RoundTol=>12);
assert(bound == -729/4096);
(bound,sol) = lowerBound (f,RoundTol=>infinity);
assert(instance(bound, RR));
-- the value is the optimum -729/4096 of the relaxation within the solver's
-- accuracy
assert(abs(bound - (-729/4096)) < 1e-7);

-- [JSAG] sec. 4: solveSOS (f-t, -t, RoundTol=>12) gives | -729/4096 |
R2 = QQ[symbol x, symbol z][symbol t];
f2 = library ("Motzkin", {x,1,z});
sol2 = solveSOS (f2-t, -t, RoundTol=>12);
assert(sol2#Parameters == matrix(QQ, {{-729/4096}}));

-- coefficient field node: Scheiderer's polynomial, six real squares, two of
-- them with weights of order 1e-9; clean(0.001, .) keeps four
fS = library("Scheiderer", QQ[symbol x, symbol y, symbol z]);
solS = solveSOS (fS);
sS = sosPoly solS;
assert(length sS == 6);
cS = clean (0.001, sS);
assert(length cS == 4);
expectedW = {.612611, .88919, 1.85689, 3.9924};
assert(all(4, i -> abs((sort coefficients cS)#i - expectedW#i) < 1e-4));
assert(all(take(sort coefficients sS, 2), w -> w < 1e-8));
