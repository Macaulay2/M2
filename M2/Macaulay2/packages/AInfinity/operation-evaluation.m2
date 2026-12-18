AInfOperations = new Type of HashTable

termDegrees := C -> hashTable for i from min C to max C list (C_i).cache.cache => i
aInfOperation AInfAlg := AInfOperations => A -> (
    C := complex A;
    new AInfOperations from {"algebra" => A, "complex" => C, "degreesByParent" => termDegrees C})

aInfOperation AInfMod := AInfOperations => F -> (
    m := aInfOperation F#"algebra";
    C := complex F;
    new AInfOperations from join(pairs m,{"module" => F,"moduleComplex" => C,"moduleDegrees" => termDegrees C}))

moduleOperationMatrix := (F,degs,formZeroMatrix) -> (
    A := F#"algebra";
    arity := #degs;
    inputs := drop(degs,-1);
    j := last degs;
    out := sum degs + arity-2;
    if any(inputs,i -> i > knownBound(A,"AInfinityResolutionThrough")) then
        error "module action needs an algebra input beyond the available algebra LengthLimit";
    if max(j,out) > knownBound(F,"AInfinityResolutionThrough") then
        error "module action needs a module input or output beyond the available module LengthLimit";
    if arity > 1 and all(inputs,i -> i > 0) and not moduleActionKnown(moduleActionBounds F,degs,false) then
        error "module action exceeds the computed TensorOrder or LengthLimit";
    if F#"mm"#?degs then return F#"mm"#degs;
    scalarAction := inputs === {0};
    if not formZeroMatrix and not scalarAction then return null;
    M := F#"natural";
    src := tensor append(apply(inputs,i -> if i == 0 then (ring M)^1 else (A#"natural")_i),M_j);
    if scalarAction then map(M_out,src,id_(M_out)) else map(M_out,src,0))

aInfOperation(AInfMod,List) := Matrix => (F,degs) -> (
    if #degs == 0 or not all(degs,i -> instance(i,ZZ)) or any(drop(degs,-1),i -> i < 0) then
        error "expected algebra input degrees followed by a module degree";
    moduleOperationMatrix(F,degs,true))

net AInfOperations := m -> net("A-infinity operations over " | toString(m#"algebra"#"ring"))

AInfOperations _ ZZ := (m,n) -> (
    if n < 1 then error "expected a positive operation arity";
    A := m#"algebra";
    C := m#"complex";
    onModule := m#?"module";
    targetComplex := if onModule then m#"moduleComplex" else C;
    args -> (
        inputs := if instance(args,Sequence) then toList args else {args};
        if #inputs != n then error("expected " | toString n | " inputs, received " | toString(#inputs));
        pieces := apply(n,j -> if onModule and j == n-1 then
            operationInput(targetComplex,m#"moduleDegrees",inputs#j,false)
            else operationInput(C,m#"degreesByParent",inputs#j,true));
        degs := pieces / first;
        j := sum degs + n - 2;
        operation := if onModule then moduleOperationMatrix(m#"module",degs,false) else operationMatrix(A,degs,false);
        value := if operation === null or operation == 0 then 0_(targetComplex_j)
            else operation * tensor(pieces / last);
        operationOutput(targetComplex,j,value)))
