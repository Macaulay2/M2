-- Monomials in the positive-degree DG variables through homological degree n.
-- Visiting degrees backwards for an exterior variable uses it at most once.
dgWindowMonomials := (P,weights,n) -> (
    bins := new MutableList from apply(n+1,i -> {});
    bins#0 = {1_P};
    scan(#weights,j -> (
        w := weights#j;
        if w > 0 and w <= n then (
            levels := toList(w..n);
            if odd w then levels = reverse levels;
            scan(levels,i -> bins#i = bins#i | apply(bins#(i-w),m -> m * P_j)))));
    apply(toList bins,b -> reverse sort b))

-- These coordinate maps are retained by the converted algebra for module
-- actions. Capture the basis and scalar map without keeping the whole window
-- computation (in particular, its temporary ideal multiples) alive.
dgMonomialCoordinates := (coeffMap,positive,mons) -> (i,images) ->
    coeffMap last coefficients(matrix {images},Variables=>positive,Monomials=>mons#i)
dgQuotientCoordinates := (P,coords) -> (i,images) -> coords(i,apply(images,f -> lift(f,P)))
dgTaylorCoordinates := (Q,U,elements) -> (i,images) -> (
    scalarPart := U.cache#("AInfinityTaylorScalarMap",Q) ??=
        map(Q,U,toList(numgens U:0_Q),
            DegreeMap => (d -> take(drop(d,1) | toList(degreeLength Q:0),degreeLength Q)));
    basisRow := matrix {elements#i};
    values := matrix {images};
    coords := values // basisRow;
    if basisRow * coords != values then error "could not express the elements in the Taylor basis";
    scalarPart coords)

-- Build D_0,...,D_n and the actual d and multiplication on these pieces.
-- For U = P/J the ambient monomials span each piece over the degree-zero
-- ring. Its relations are precisely the monomial multiples of generators
-- of J of the required homological degree. This works for torsion over D_0.
dgWindow = (D,n,withOperations) -> (
    U := underlyingAlgebra D;
    Q := underlyingRing D;
    if D#?"TaylorProductMatrix" then (
        faceElements := take(U.cache#"TaylorFaceElements",n+1);
        faceCoords := dgTaylorCoordinates(Q,U,faceElements);
        if not withOperations then (
            modules := hashTable for i from 0 to n list i => Q^(apply(faceElements#i,f ->
                -take(drop(degree f,1) | toList(degreeLength Q:0),degreeLength Q)));
            return (modules,null,null,faceElements,faceCoords));
        ds := hashTable for i from 1 to n list i => polyDifferential(i,D);
        faceModules := hashTable prepend(0 => Q^1,for i from 1 to n list i => source(ds#i));
        mu := D#"TaylorProductMatrix";
        faceProducts := hashTable flatten for p from 1 to n list for q from 1 to n-p list
            {p,q} => mu(D,p,q);
        return (faceModules,ds,faceProducts,faceElements,faceCoords));
    quotient := instance(U,QuotientRing);
    P := if quotient then ring presentation U else U;
    weights := generatorDegrees D / first;
    scalars := select(toList(0..< #weights),j -> weights#j == 0);
    positive := select(toList(0..< #weights),j -> weights#j > 0);
    -- An internal grading belongs to the base ring; fields can be ungraded.
    internalDegree := d -> take(drop(d,1) | toList(degreeLength Q:0),degreeLength Q);
    homogeneousDegree := f -> (
        ds := unique apply(exponents f,es -> sum apply(weights,es,times));
        if #ds =!= 1 then error "aInfAlg: expected a homologically homogeneous DG presentation";
        first ds);
    relationsByDegree := if quotient then apply(select(flatten entries presentation U,f -> f != 0),
        f -> (homogeneousDegree f,f)) else {};
    -- Two windows of the same algebra must use the *same* scalar ring even
    -- when D_0 requires a new polynomial or quotient ring. This map depends
    -- only on the graded ring, so changing the DG differential is harmless.
    scalarKey := ("AInfinityDGScalarMap",Q,scalars);
    coeffMap := U.cache#scalarKey ??= (
        S := if #scalars == 0 then Q else Q[apply(scalars,j -> P_j),
            Join => false, Degrees => apply(scalars,j -> internalDegree degree P_j)];
        scalarImages := apply(#weights,j ->
            if weights#j > 0 then 0_S else S_(position(scalars,i -> i == j)));
        scalarPart := map(S,P,scalarImages,DegreeMap=>internalDegree);
        scalarRelations := apply(select(relationsByDegree,r -> r#0 == 0),r -> scalarPart(r#1));
        if #scalarRelations == 0 then scalarPart
        else map(S / ideal scalarRelations,S) * scalarPart);
    R := target coeffMap;
    allMonomials := dgWindowMonomials(P,weights,n);
    -- Monomials killed individually (such as t^2 modulo t^2) can be dropped.
    mons := if quotient then apply(allMonomials,b -> select(b,m -> promote(m,U) != 0))
        else allMonomials;
    coordinateMatrix := dgMonomialCoordinates(coeffMap,positive,mons);
    pieces := hashTable for i from 0 to n list (
        if i == 0 then 0 => R^1
        else (
            F := R^(apply(mons#i,m -> -internalDegree degree m));
            i => if numgens F == 0 then F else (
                cols := flatten apply(select(relationsByDegree,r -> r#0 > 0 and r#0 <= i),
                    r -> apply(allMonomials#(i-r#0),b -> b * r#1));
                if #cols == 0 then F else coker map(F,,coordinateMatrix(i,cols)))));
    coordinates := if quotient then dgQuotientCoordinates(P,coordinateMatrix) else coordinateMatrix;
    if not withOperations then return (pieces,null,null,mons,coordinates);
    component := (i,src,images) -> (
        tgt := pieces#i;
        if numgens src == 0 or numgens tgt == 0 then map(tgt,src,0)
        else map(tgt,src,coordinateMatrix(i,images)));
    hasDiff := differential D =!= {};
    diffs := hashTable for i from 1 to n list (
        images := apply(mons#i,m -> if hasDiff then lift(diff(D,promote(m,U)),P) else 0_P);
        if any(images,f -> f != 0 and homogeneousDegree f != i-1) then
            error "aInfAlg: the DG differential must lower homological degree by one";
        i => component(i-1,pieces#i,images));
    -- The unit action is implicit in AInfAlg. Index only the degrees with
    -- generators, so long stretches of empty pieces form no tensor products.
    occupied := select(toList(1..n),i -> numgens pieces#i > 0);
    products := hashTable flatten for p in occupied list (
        for q in occupied when q <= n-p list (
            if numgens pieces#(p+q) == 0 then continue;
            src := pieces#p ** pieces#q;
            {p,q} => component(p+q,src,flatten table(mons#p,mons#q,times))));
    -- Module conversion uses these same generators and coordinates for
    -- the algebra action, including when a homogeneous piece has relations.
    (pieces,diffs,products,mons,coordinates))
