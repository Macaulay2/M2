-- Run with M2 --script benchmarks.m2 and the package on the load path.
needsPackage "HomotopyLieAlgebra";

-- Seventh syzygy of the module presented by a two-row circulant matrix
-- over the quartic complete intersection.
R = (ZZ/101)[a,b,c];
S = R/ideal(a^4,b^4,c^4);
A = koszulComplexDGA ideal S;
phi = map(S,R);
N = coker (phi matrix{{R_0,R_1,R_2},{R_1,R_2,R_0}});
F = freeResolution(N, LengthLimit => 8);
M = pushForward(phi, coker F.dd_8);

LM = time lInfinityModule(A, M, EndDegree => 2, GradeLimit => 1);
DGM = LM#"dgmodule";
assert(tally(DGM.Degrees / first) == new Tally from {0 => 24, 1 => 31, 2 => 39, 3 => 48});
assert(time isMinimalSemifreeResolution DGM);
assert(time isLInfinityModule(LM,3));
