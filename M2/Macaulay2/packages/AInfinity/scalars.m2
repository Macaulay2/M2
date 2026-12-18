-- These bounds describe the supplied operations and survive tensoring.
-- Coordinates for a DG presentation or a resolution at a point belong to
-- the original ring, and element-evaluation caches belong to its modules.
scalarExtensionCache = X -> new CacheTable from select(pairs X.cache,(k,v) -> member(k,{
    "AInfinityLimit","AInfinityOrder","AInfinityResolutionThrough","AInfinityCheckLimit",
    "AInfinityCheckOrder","AInfinityActionBounds","AInfinityStrictDG"}))

-- A RingMap can be constructed from variable images even when they do
-- not annihilate the defining relations. Check these images in the
-- ambient polynomial ring, before reduction in the source quotient.
checkScalarSubstitution := phi -> (
    Q := source phi;
    S := target phi;
    images := matrix phi;
    offset := 0;
    while instance(Q,PolynomialRing) or instance(Q,QuotientRing) do (
        if instance(Q,QuotientRing) then (
            rel := presentation Q;
            ambientMap := map(S,ring rel,images_(toList(offset..<numcols images)));
            if ambientMap rel != 0 then error "baseChange: the scalar substitution does not annihilate the defining relations");
        offset = offset + numgens Q;
        Q = try coefficientRing Q else null);
    if Q === QQ and char S > 0 and 1_S != 0 then
        error "baseChange: rational coefficients cannot map to a nonzero ring of positive characteristic")

extendStructureScalars := (X,phi) -> (
    if source phi =!= ring X#"natural" then
        error "baseChange: the source of the ring map must be the base ring of the structure";
    S := target phi;
    if S === source phi and phi === id_S then return X;
    shifted := class X === SAInfAlg or class X === SAInfMod;
    modulePart := X#?"algebra";
    if not modulePart then checkScalarSubstitution phi;
    C := phi ** X#"natural";
    A := if modulePart then baseChange(X#"algebra",phi);
    algebraTerms := if modulePart then A#"natural" else C;
    -- Tensor each term using its presentation. Rebuild each operation on
    -- these terms using the images of its generator coordinates. In
    -- particular, a nonflat specialization may kill a relation.
    extendMap := (dst,src,f) -> (
        g := phi cover f;
        map(dst,src,g,Degree=>degree g));
    ops := applyPairs(X#"mm",(k,f) -> (
        inputs := if modulePart then append(apply(drop(k,-1),i -> algebraTerms_i),C_(last k))
                  else apply(k,i -> C_i);
        out := sum k + (if shifted then -1 else #k-2);
        (k,extendMap(C_out,tensor inputs,f))));
    fields := if modulePart then {"algebra"=>A} else (
        bottom := if shifted then 2 else 1;
        {"ring"=>S,"d"=>extendMap(S^1,C_bottom,X#"d")});
    Y := new (class X) from hashTable join(fields,{"natural"=>C,"mm"=>ops,cache=>scalarExtensionCache X});
    -- Conversion of a DG module needs coordinates over the current ring.
    -- Comparing overlapping snapshots only needs their common DG origin
    -- and the composite scalar map, including degrees and coefficients.
    if not modulePart then (
        if X.cache#?"AInfinityScalarOrigin" then (
            (origin,previous) := X.cache#"AInfinityScalarOrigin";
            Y.cache#"AInfinityScalarOrigin" = (origin,phi * previous))
        else if X.cache#?"AInfinityDGSource" then
            Y.cache#"AInfinityScalarOrigin" = (X.cache#"AInfinityDGSource",phi));
    Y)

scan({AInfAlg,SAInfAlg,AInfMod,SAInfMod},T -> (
    baseChange(T,RingMap) := T => opts -> (X,phi) -> extendStructureScalars(X,phi);
    baseChange(T,Ring) := T => opts -> (X,S) -> (
        Q := ring X#"natural";
        if Q === S then X else baseChange(X,map(S,Q)));
    RingMap ** T := T => (phi,X) -> baseChange(X,phi);
    T ** RingMap := T => (X,phi) -> baseChange(X,phi);
    Ring ** T := T => (S,X) -> baseChange(X,S);
    T ** Ring := T => (X,S) -> baseChange(X,S)))
