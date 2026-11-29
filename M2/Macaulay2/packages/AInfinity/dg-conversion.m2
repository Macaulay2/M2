-- A DG algebra supplies its differential and its associative multiplication
-- in the original grading. The unit and its scalar action are implicit in
-- the typed algebra, whose operation table uses only positive input degrees.
dgDegreeBound = D -> (
    if D#?"TaylorProductMatrix" then return maxDegree D;
    positive := select(generatorDegrees D / first,i -> i > 0);
    if all(positive,odd) then sum positive else infinity)

aInfAlg DGAlgebra := AInfAlg => o -> D -> (
    weights := generatorDegrees D / first;
    if any(weights,i -> i < 0) then error "aInfAlg requires nonnegative homological degrees";
    limit := o.LengthLimit;
    if limit =!= infinity and (not instance(limit,ZZ) or limit < 0) then
        error "LengthLimit must be a nonnegative integer or infinity";
    if o.TensorOrder =!= infinity and (not instance(o.TensorOrder,ZZ) or o.TensorOrder < 2) then
        error "conversion of a DG algebra requires TensorOrder at least two";
    bound := dgDegreeBound D;
    if limit === infinity and bound === infinity then
        error "specify a finite LengthLimit for a DG algebra with an even positive-degree generator";
    limit = min(limit,bound);
    (pieces,diffs,products,basisElements,coordinates) := dgWindow(D,limit,true);
    Q := ring(pieces#0);
    C := if limit == 0 then complex(Q^0,Base=>1)
         else complex(for i from 1 to limit list pieces#i, Base=>1);
    d := if limit == 0 then map(Q^1,C_1,0) else diffs#1;
    ops := hashTable join(for i from 2 to limit list {i} => diffs#i,pairs products);
    A := aInfAlg(Q,C,ops,d);
    A.cache#"AInfinityDGSource" = (D,underlyingAlgebra D,differential D);
    A.cache#"AInfinityDGBasis" = basisElements;
    A.cache#"AInfinityDGCoordinates" = coordinates;
    A.cache#"AInfinityStrictDG" = true;
    A.cache#"AInfinityLimit" = limit;
    if limit < bound then (
        A.cache#"AInfinityResolutionThrough" = limit;
        A.cache#"AInfinityCheckLimit" = limit-1);
    A)

aInfOperation = method()
-- Element evaluation can return a zero vector directly when a block vanishes.
-- In both interfaces the available window is checked before inferring a zero.
operationMatrix = (A,degs,formZeroMatrix) -> (
    arity := #degs;
    output := sum degs + arity-2;
    bounds := A.cache;
    if bounds#?"AInfinityResolutionThrough" and
        max(append(degs,output)) > bounds#"AInfinityResolutionThrough" then
        error "operation needs a source or target beyond the available LengthLimit";
    lowest := min degs;
    -- Applying d to a scalar yields a graded zero in degree -1. Such
    -- outputs can be used in a nested evaluation; the source tensor is zero.
    if lowest < 0 then return null;
    reduced := lowest > 0;
    if reduced and arity > 1 and (
        (bounds#?"AInfinityCheckOrder" and arity > bounds#"AInfinityCheckOrder") or
        (bounds#?"AInfinityCheckLimit" and output > bounds#"AInfinityCheckLimit"+1)) then
        error "operation exceeds the computed TensorOrder or LengthLimit";
    if degs === {1} then return A#"d";
    if A#"mm"#?degs then return A#"mm"#degs;
    unitProduct := arity == 2 and not reduced;
    if not formZeroMatrix and not unitProduct then return null;
    C := A#"natural";
    piece := i -> if i == 0 then (ring C)^1 else C_i;
    src := tensor apply(degs,piece);
    dst := piece output;
    if unitProduct then map(dst,src,id_dst)
    else map(dst,src,0))

aInfOperation(AInfAlg,List) := Matrix => (A,degs) -> (
    if #degs == 0 or not all(degs,i -> instance(i,ZZ) and i >= 0) then
        error "expected a nonempty list of nonnegative homological degrees";
    operationMatrix(A,degs,true))
