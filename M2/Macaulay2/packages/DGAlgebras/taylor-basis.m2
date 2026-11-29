-- The oriented faces form a free basis over the polynomial ring even
-- when the pruned algebra presentation contains even generators.
taylorFacesInDegree := (A,n) -> (
    faces := A#"TaylorFaces";
    if n < 0 or n >= #faces then {} else faces#n)

taylorFreeModule := (A,n) -> A.cache#("TaylorFreeModule",n) ??= (
    dl := degreeLength A.ring;
    shifts := apply(taylorFacesInDegree(A,n),F ->
        -take(drop(degree(A#"TaylorBasis"#F),1) | toList(dl:0),dl));
    (A.ring)^shifts)

taylorFacePositions := A -> A.cache#"TaylorFacePositions" ??= hashTable flatten(
    for faces in A#"TaylorFaces" list apply(#faces,i -> faces#i => i))

taylorDifferentialMatrix = (A,n) -> (
    sourceModule := taylorFreeModule(A,n);
    targetModule := taylorFreeModule(A,n-1);
    if numgens sourceModule == 0 or numgens targetModule == 0 then return map(targetModule,sourceModule,0);
    faces := taylorFacesInDegree(A,n);
    if A#?"TaylorDifferential" and A.diff === A#"TaylorDifferential" then (
        pos := taylorFacePositions A;
        entriesList := flatten apply(#faces,j -> apply(
            taylorBoundaryTerms(faces#j,A#"TaylorLabels",A#"TaylorCoefficients"),
            (G,c) -> (pos#G,j) => taylorScalar(A,c)));
        return map(targetModule,sourceModule,entriesList));
    -- setDiff can replace the Taylor differential. The basis survives,
    -- and division by its row gives the unique polynomial coefficients.
    images := apply(faces,F -> diff(A,A#"TaylorBasis"#F));
    if any(images,y -> y != 0 and first degree y != n-1) then
        error "the differential must lower Taylor homological degree by one";
    map(targetModule,sourceModule,dgBasisCoefficients(A,matrix {images},getBasis(n-1,A))))

-- A nonzero product column corresponds to an ordered partition of a face.
-- Generate these columns directly so overlapping pairs cost no storage.
taylorProductMatrix = (A,p,q) -> (
    targetFaces := taylorFacesInDegree(A,p+q);
    pos := taylorFacePositions A;
    rightRank := #(taylorFacesInDegree(A,q));
    entriesList := flatten apply(#targetFaces,r -> (
        H := targetFaces#r;
        for F in subsets(H,p) list (
            G := select(H,i -> not member(i,F));
            col := pos#F*rightRank+pos#G;
            (r,col) => taylorScalar(A,taylorProductFactor(F,G,A#"TaylorLabels")))));
    map(taylorFreeModule(A,p+q),taylorFreeModule(A,p)**taylorFreeModule(A,q),entriesList))
