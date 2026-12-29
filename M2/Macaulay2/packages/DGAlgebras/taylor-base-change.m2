-- Extend phi on coefficients and send each Taylor variable to its counterpart.
-- The full generator matrix also specifies the images in coefficient towers.
taylorBaseChange = (A,phi,opts) -> (
    S := target phi;
    U := underlyingAlgebra A;
    degs := apply(generatorDegrees A,d -> {first d} | phi.cache.DegreeMap(drop(d,1)));
    B := freeDGAlgebra(S,degs,Variable=>apply(gens U,baseName));
    P := underlyingAlgebra B;
    extendMap := (fromRing,toRing) -> map(toRing,fromRing,
        gens toRing | apply(flatten entries matrix phi,c -> promote(c,toRing)));
    if instance(U,QuotientRing) then (
        eqs := gens ideal U;
        push := extendMap(ring eqs,P);
        B.natural = P / ideal(push eqs));
    V := underlyingAlgebra B;
    transfer := extendMap(U,V);
    diffs := apply(gens U,v -> transfer ((differential A) v));
    setDiff(B,diffs,InitializeComplex=>false,InitializeDegreeZeroHomology=>false);
    scan({"TaylorFaces","TaylorLabels","TaylorCoefficients","TaylorGeneratorFaces","TaylorProductMatrix"},
        key -> B#key = A#key);
    B#"TaylorCoefficientMap" = if A#?"TaylorCoefficientMap" then phi * A#"TaylorCoefficientMap" else phi;
    B#"TaylorBasis" = applyValues(A#"TaylorBasis",f -> transfer f);
    if A#?"TaylorDifferential" and differential A === A#"TaylorDifferential" then
        B#"TaylorDifferential" = differential B;
    V.cache#"TaylorFaceElements" = apply(B#"TaylorFaces",level -> apply(level,F -> B#"TaylorBasis"#F));
    if opts.InitializeDegreeZeroHomology then B.zerothHomology = taylorZerothHomology B;
    if opts.InitializeComplex then B.dd = (dgComplex B).dd;
    B)
