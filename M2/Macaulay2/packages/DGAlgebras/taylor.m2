-- Faces are increasing lists of vertex indices, oriented in that order.
taylorHasRelations = A -> A#?"TaylorFaces" and instance(A.natural,QuotientRing)

taylorZerothHomology = A -> (
    S := A.ring;
    I := ideal polyDifferential(1,A);
    if I == 0 then S
    -- Basic fields such as QQ require a polynomial presentation for the zero ring.
    else if isField S then S[]/1
    else if isPolynomialRing S and I == ideal vars S
        then coefficientRing S else S/I)

-- After setDiff the new derivation on the polynomial presentation must
-- carry its defining relations to zero in the quotient.
taylorDifferentialDescends = A -> (
    if A#?"TaylorDifferential" and A.diff === A#"TaylorDifferential" then return true;
    U := A.natural;
    eqs := gens ideal U;
    P := ring eqs;
    lifted := new DGAlgebra from {symbol natural => P,
        symbol diff => map(P,P,apply(gens U,v -> lift(A.diff v,P)))};
    all(flatten entries eqs,r -> promote(diff(lifted,r),U) == 0))

taylorScalar = (A,c) -> if A#?"TaylorCoefficientMap" then (A#"TaylorCoefficientMap") c else c

taylorShuffleSign = (F,G) -> (-1)^(sum(F,i -> #select(G,j -> j < i)))

taylorProductFactor = (F,G,labels) -> (
    unionFace := sort(F | G);
    taylorShuffleSign(F,G) * ((labels#F * labels#G) // labels#unionFace))

taylorBoundaryTerms = (F,labels,coeffs) -> apply(#F,j -> (
    facet := drop(F,{j,j});
    (facet,(-1)^j * coeffs#(F#j) * (labels#F // labels#facet))))

taylorComplexDGA = method(TypicalValue => DGAlgebra, Options => {Variable => "T"})

taylorComplexDGA(Ring,List) := DGAlgebra => opts -> (S,monoms) -> (
    if not isPolynomialRing S or not isCommutative S or (options S).Inverses
        or (options S).SkewCommutative =!= {} then
        error "taylorComplexDGA expects an ordinary commutative polynomial ring";
    monoms = apply(monoms,m -> if instance(m,RingElement) and ring m === S then m
        else if instance(m,Number) or (instance(m,RingElement) and ring m === coefficientRing S)
        then promote(m,S) else error "expected monomials in the same polynomial ring");
    if not all(monoms,m -> size m == 1 and isUnit leadCoefficient m) then
        error "expected nonzero monomials with unit coefficients";

    n := #monoms;
    faces := apply(n+1,p -> sort subsets(n,p));
    coeffs := apply(monoms,m -> promote(leadCoefficient m,S));
    powers := apply(monoms,m -> first exponents m);
    neighbors := apply(n,i -> select(toList(0..<n), j ->
        any(numgens S,k -> powers#i#k > 0 and powers#j#k > 0)));
    components := new MutableHashTable from {{} => {}};
    labels := new MutableHashTable from {{} => 1_S};
    scan(drop(faces,1),level -> scan(level,F -> (
        j := last F;
        smaller := drop(F,-1);
        old := components#smaller;
        adjacent := B -> any(B,i -> member(i,neighbors#j));
        joined := sort(flatten select(old,adjacent) | {j});
        components#F = append(select(old,B -> not adjacent B),joined);
        exps := apply(first exponents labels#smaller,powers#j,max);
        labels#F = 1_S * product(apply(gens S,exps,(x,a) -> x^a)))));
    labels = new HashTable from labels;

    -- A face factors with unit coefficient precisely across a partition
    -- with coprime labels. The connected components of the support graph
    -- therefore eliminate every redundant variable before building the ring.
    connected := select(flatten faces,F -> #(components#F) == 1);
    degs := apply(connected,F -> {#F} | degree labels#F);
    D := freeDGAlgebra(S,degs,opts);
    P := underlyingAlgebra D;
    variableOf := hashTable apply(#connected,i -> connected#i => P_i);
    oriented := F -> (
        blocks := components#F;
        word := flatten blocks;
        sign := (-1)^(sum(#word,i -> #select(take(word,i),j -> j > word#i)));
        sign * 1_P * product apply(blocks,B -> variableOf#B));
    faceMonomials := hashTable apply(flatten faces,F -> F => oriented F);

    -- Two disjoint connected faces with no edge between them already
    -- multiply to their component word. The other generator pairs either
    -- overlap (zero) or merge to one connected generator with a scalar.
    relations := flatten for i from 0 to #connected-1 list (
        F := connected#i;
        for j from i to #connected-1 list (
            G := connected#j;
            lhs := P_i * P_j;
            if any(F,v -> member(v,G)) then (
                if lhs == 0 then continue;
                lhs)
            else (
                H := sort(F | G);
                if #(components#H) != 1 then continue;
                lhs - promote(taylorProductFactor(F,G,labels),P) * variableOf#H)));
    U := if #relations == 0 then P else P / ideal relations;
    D.natural = U;
    basisElements := applyValues(faceMonomials,m -> promote(m,U));
    diffs := apply(connected,F -> sum(taylorBoundaryTerms(F,labels,coeffs),
        (facet,c) -> promote(c,U) * basisElements#facet));
    setDiff(D,diffs,InitializeComplex=>false,InitializeDegreeZeroHomology=>false);
    D#"TaylorFaces" = faces;
    D#"TaylorLabels" = labels;
    D#"TaylorCoefficients" = coeffs;
    D#"TaylorBasis" = basisElements;
    D#"TaylorGeneratorFaces" = connected;
    D#"TaylorDifferential" = differential D;
    D#"TaylorProductMatrix" = taylorProductMatrix;
    U.cache#"TaylorFaceElements" = apply(faces,L -> apply(L,F -> basisElements#F));
    D.zerothHomology = taylorZerothHomology D;
    D.dd = (dgComplex D).dd;
    D)

taylorComplexDGA List := DGAlgebra => opts -> mons -> (
    if #mons == 0 then error "specify the ground ring as taylorComplexDGA(S,{}) for the empty list";
    at := position(mons,m -> instance(m,RingElement) and isPolynomialRing ring m);
    if at === null then error "specify the polynomial ring as taylorComplexDGA(S,monomials)";
    taylorComplexDGA(ring mons#at,mons,opts))

taylorComplexDGA Ideal := DGAlgebra => opts -> I ->
    taylorComplexDGA(ring I,if I == 0 then {} else flatten entries gens I,opts)

taylorComplexDGA MonomialIdeal := DGAlgebra => opts -> I ->
    taylorComplexDGA(ring I,if I == 0 then {} else flatten entries mingens I,opts)
