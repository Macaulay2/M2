-- Resolve each module generator separately over D_0.  In degree i, the
-- generator e_j of degree g_j contributes the shifted piece D_(i-g_j).
-- The degree-i multiples of each homogeneous relation give its presentation.
dgModulePieces := (A,M,lo,hi) -> (
    D := M.dgAlgebra;
    U := underlyingAlgebra D;
    R := A#"ring";
    genDegrees := degrees M;
    offsets := genDegrees / first;
    r := #offsets;
    needed := if r == 0 then 0 else min(dgDegreeBound D,max(0,hi-min offsets));
    algebraPiece := i -> if i == 0 then R^1 else (A#"natural")_i;
    allElements := A.cache#"AInfinityDGBasis";
    coords := A.cache#"AInfinityDGCoordinates";
    -- For a submodule whose generators start later than those of its ambient
    -- module, writing the inclusion in degree hi can need extra algebra
    -- coefficients. They require graded pieces only.
    if needed > knownBound(A,"AInfinityLimit") then (
        (ambientPieces,unusedDiffs,unusedProducts,ambientBasis,ambientCoords) := dgWindow(D,needed,false);
        algebraPiece = i -> ambientPieces#i;
        allElements = ambientBasis;
        coords = ambientCoords);
    elements := apply(take(allElements,needed+1),row ->
        if #row == 0 or ring first row === U then row else apply(row,f -> promote(f,U)));
    mons := i -> if i < 0 or i >= #elements then {} else elements#i;
    shifts := apply(genDegrees,d -> -take(drop(d,1) | toList(degreeLength R:0),degreeLength R));
    active := i -> select(r,j -> #(mons(i-offsets#j)) > 0);
    levels := toList(lo..hi);
    covers := hashTable for i in levels list (
        parts := apply(active i,j -> algebraPiece(i-offsets#j) ** R^{shifts#j});
        i => if #parts == 0 then R^0 else directSum parts);
    basisPairs := hashTable for i in levels list
        i => flatten apply(active i,j -> apply(mons(i-offsets#j),b -> (j,b)));
    -- The columns are vectors in the coordinates of the original DG generators.
    -- Each row of DG coefficients expands in the same basis used by aInfAlg.
    expandColumns := (i,cols) -> fold((s,t) -> s || t,apply(active i,j ->
        coords(i-offsets#j,apply(cols,col -> col#j))));
    weights := generatorDegrees D / first;
    columnDegrees := col -> unique flatten apply(r,j ->
        apply(exponents col#j,e -> offsets#j + sum apply(weights,e,times)));
    pieces := if instance(M,DGSubmodule) then (
        (tgtPieces,tgtCoords) := take(dgModulePieces(A,ambient M,lo,hi),2);
        inc := (inclusion M).natural;
        hashTable for i in levels list (
            src := covers#i; tgt := tgtPieces#i;
            f := if numgens src == 0 or numgens tgt == 0 then map(tgt,src,0)
                else map(tgt,src,tgtCoords(i,apply(basisPairs#i,(j,b) -> apply(entries inc_j,x -> b*x))));
            -- Preserve coordinates of all the specified generators and
            -- impose their relations over D_0 in this degree.
            i => coker map(src,,gens ker f)))
    else (
        rels := presentation M.natural;
        relColumns := apply(select(numcols rels,c -> rels_{c} != 0),c -> (
            col := entries rels_c;
            ds := columnDegrees col;
            if #ds != 1 then error "aInfMod: expected homologically homogeneous DG module relations";
            (first ds,col)));
        hashTable for i in levels list (
            cols := flatten apply(relColumns,(d,col) -> apply(mons(i-d),m -> apply(col,f -> m*f)));
            i => if #cols == 0 or numgens covers#i == 0 then covers#i
                else coker map(covers#i,,expandColumns(i,cols))));
    (pieces,expandColumns,basisPairs,mons,columnDegrees))

dgModuleWindow := (A,M,lo,hi) -> (
    D := M.dgAlgebra;
    U := underlyingAlgebra D;
    offsets := (degrees M) / first;
    r := #offsets;
    (pieces,expandColumns,basisPairs,mons,columnDegrees) := dgModulePieces(A,M,lo,hi);
    levels := toList(lo..hi);
    C := complex(apply(levels,i -> pieces#i),Base=>lo);
    diffColumns := apply(r,j -> (
        if offsets#j > hi then return {};
        v := M.diff#j;
        if module v =!= M.natural then error "aInfMod: differential vector has the wrong parent module";
        col := entries v;
        if any(columnDegrees col,d -> d != offsets#j-1) then
            error "aInfMod: the DG module differential must lower homological degree by one";
        col));
    component := (i,src,cols) -> if numgens src == 0 or numgens pieces#i == 0 then map(pieces#i,src,0)
        else map(pieces#i,src,expandColumns(i,cols));
    ds := for i from lo+1 to hi list (
        cols := apply(basisPairs#i,(j,b) -> (
            db := if differential D === {} then 0_U else diff(D,b);
            sign := (-1)^(i-offsets#j);
            apply(r,k -> (if k == j then db else 0_U) + sign*b*(diffColumns#j)#k)));
        d := component(i-1,pieces#i,cols);
        if not isWellDefined d then error "aInfMod: differential does not descend to the presented module";
        {i} => d);
    if any(1..< #ds,j -> last(ds#(j-1)) * last(ds#j) != 0) then
        error "aInfMod: the DG module differential does not square to zero";
    ops := flatten for p from 1 to min(knownBound(A,"AInfinityLimit"),hi-lo) list (
        for j from lo to hi-p when #(mons p) > 0 list (
            src := (A#"natural")_p ** pieces#j;
            if numgens src == 0 or numgens pieces#(j+p) == 0 then continue;
            cols := flatten table(mons p,basisPairs#j,(a,pair) -> (
                (g,b) := pair;
                apply(r,k -> if k == g then a*b else 0_U)));
            {p,j} => component(j+p,src,cols)));
    (C,hashTable join(ds,ops)))

convertDGModule := (supplied,M,o) -> (
    D := M.dgAlgebra;
    offsets := (degrees M) / first;
    lo := if #offsets == 0 then 0 else min offsets;
    requested := o.LengthLimit;
    if requested =!= infinity and not instance(requested,ZZ) then
        error "aInfMod: LengthLimit must be an integer homological degree or infinity";
    if o.TensorOrder =!= null and o.TensorOrder =!= infinity
        and (not instance(o.TensorOrder,ZZ) or o.TensorOrder < 2) then
        error "conversion of a DG module requires TensorOrder at least two";
    if supplied === null and #offsets > 0 and requested === infinity and dgDegreeBound D === infinity then
        error "aInfMod: specify a finite module LengthLimit or supply a converted algebra with a finite window";
    A := if supplied =!= null then supplied
        else aInfAlg(D,LengthLimit => if #offsets == 0 then 0 else max(0,requested-lo));
    if not A.cache#?"AInfinityDGSource" or A.cache#"AInfinityDGSource" =!= (D,underlyingAlgebra D,differential D) then
        error "aInfMod: convert the module's current DG algebra with aInfAlg";
    if knownBound(A,"AInfinityCheckOrder") < 2 then
        error "aInfMod: the supplied algebra must include its binary product";
    bound := if #offsets == 0 then 0 else max offsets + dgDegreeBound D;
    available := knownBound(A,"AInfinityResolutionThrough") + lo;
    hi := min(bound,if requested === infinity then available else requested);
    if #offsets > 0 and hi > available then
        error "aInfMod: the supplied algebra window is too short for these module degrees";
    R := A#"ring";
    (C,mm) := if #offsets == 0 or hi < lo then (complex(R^0,Base=>hi),hashTable {})
        else dgModuleWindow(A,M,lo,hi);
    X := typedModule(AInfMod,A,C,mm,options aInfMod,true);
    X.cache#"AInfinityStrictDG" = true;
    if hi < bound and #offsets > 0 then (
        X.cache#"AInfinityResolutionThrough" = hi;
        X.cache#"AInfinityCheckLimit" = min(knownBound(X,"AInfinityCheckLimit"),hi-1));
    X)

aInfMod DGModule := AInfMod => o -> M -> convertDGModule(null,M,o)
aInfMod DGQuotientModule := AInfMod => o -> M -> convertDGModule(null,M,o)
aInfMod(AInfAlg,DGModule) := AInfMod => o -> (A,M) -> convertDGModule(A,M,o)
aInfMod(AInfAlg,DGQuotientModule) := AInfMod => o -> (A,M) -> convertDGModule(A,M,o)
