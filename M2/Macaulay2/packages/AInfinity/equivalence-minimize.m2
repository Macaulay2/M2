minimizingEquivalence = method(TypicalValue => HomotopyEquivalence, Options => {LengthLimit => infinity})

-- Given q = 1-ip with pi = 1, construct the contracting homotopy on
-- ker p one degree at a time. If du+ud=q and u=quq, then udu still
-- contracts ker p and (udu)^2=0. Its j-th block is u_j d_(j+1) u_j.
splitMinimizingHomotopy := (C,q) -> (
    (lo,hi) := concentration C;
    previous := map(C_lo,C_(lo-1),0);
    blocks := new MutableHashTable;
    for j from lo to hi do (
        boundary := q_j-previous*C.dd_j;
        if boundary == 0 then previous = map(C_(j+1),C_j,0)
        else (
            d := C.dd_(j+1);
            if d == 0 then error("missing boundary in minimized complex at degree ",toString j);
            previous = q_(j+1)*(boundary // d)*q_j;
            if d*previous != boundary then
                error("unable to lift the minimizing homotopy in degree ",toString j);
            blocks#j = previous*d*previous));
    map(C,C,new HashTable from blocks,Degree=>1))

freeMinimizingData := C -> (
    if C.dd == 0 then (
        z := map(C,C,0,Degree=>1);
        return (C,id_C,id_C,z,z));

    V := minimize C;
    if not isFree V or not isHomogeneous V or not isWellDefined V then
        error "minimize did not produce a well-defined graded free complex";
    p := V.cache.minimizingMap;
    i := liftMapAlongQuasiIsomorphism(id_V,p);
    if not isComplexMorphism p or not isComplexMorphism i then
        error "minimize did not produce mutually inverse maps up to chain homotopy";
    defect := id_C-i*p;
    split := p*i == id_V;
    h := if defect == 0 then map(C,C,0,Degree=>1)
         else if split then splitMinimizingHomotopy(C,defect)
         else nullHomotopy defect;
    k := if split then map(V,V,0,Degree=>1) else homotopyMap i;
    -- Even for an ambient snapshot, the computed homotopies must solve
    -- the equations on the entire finite complex that was minimized.
    if C.dd*h+h*C.dd != defect or V.dd*k+k*V.dd != id_V-p*i then
        error "could not verify the homotopy equivalence returned by minimization";
    (V,p,i,h,k))

minimizingEquivalence AInfAlg :=
minimizingEquivalence SAInfAlg :=
minimizingEquivalence AInfMod :=
minimizingEquivalence SAInfMod := HomotopyEquivalence => o -> A -> (
    if o.LengthLimit =!= infinity then (
        convert := if class A === AInfMod then aInfMod else if class A === SAInfMod then sAInfMod
            else if class A === AInfAlg then aInfAlg else sAInfAlg;
        A = convert(A,LengthLimit=>o.LengthLimit));
    C := complex A;
    if not isWellDefined C then error "expected a well-defined underlying complex";
    limit := knownBound(A,"AInfinityResolutionThrough");
    -- A specialized presentation can still contain scalar relations. Over
    -- a field pruning chooses bases and gives a chain isomorphism D --> C.
    free := isFree C;
    if not isHomogeneous C or (not free and not isField ring C) then
        error "minimizingEquivalence requires a graded complex of free modules";
    D := if free then C else prune C;
    basis := if not free then (
        if not isFree D then error "could not obtain free presentations of the vector spaces";
        D.cache.pruningMap);
    (V,p,i,h,k) := freeMinimizingData D;
    if basis =!= null then (
        inv := basis^-1;
        if basis*inv != id_C or inv*basis != id_D then error "could not verify the change of basis";
        p = p*inv;
        i = basis*i;
        h = basis*h*inv);
    homotopyEquivalence(A,V,{p,i},{h,k},TargetLimit=>limit))

minimizingEquivalence DGModule :=
minimizingEquivalence DGQuotientModule := HomotopyEquivalence => o -> M ->
    minimizingEquivalence aInfMod(M,LengthLimit=>o.LengthLimit)
