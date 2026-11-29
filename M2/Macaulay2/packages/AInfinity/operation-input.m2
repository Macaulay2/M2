-- The same module object may occur in several homological degrees. Give each
-- such occurrence its own Core module cache. This leaves its presentation
-- and internal grading intact while distinguishing ordinary vectors by parent.
operationComplex = (A,C) -> (
    terms := toList(min C..max C);
    parents := apply(terms,i -> (C_i).cache.cache);
    if #unique parents == #parents then return C;
    counts := tally parents;
    pieces := hashTable apply(terms,parents,(i,p) -> (
        M := C_i;
        i => if counts#p == 1 then M else A.cache#("AInfinityOperationPiece",i,p) ??= (
            -- Direct-sum labels and formation are Core metadata on the cache.
            -- Derived objects such as a previously cached complex can be rebuilt.
            metadata := select(pairs M.cache,(k,v) -> member(k,
                {symbol components,symbol indices,symbol indexComponents,symbol formation}));
            fresh := new CacheTable from prepend(cache => new MutableHashTable,metadata);
            new Module of Vector from applyPairs(M,(k,v) -> (k,if k === cache then fresh else v)))));
    complex(for i from min C+1 to max C list map(pieces#(i-1),pieces#i,C.dd_i),Base=>min C))

operationInput = (C,degreesByParent,input,algebraInput) -> (
    if instance(input,Option) then (
        (i,v) := toSequence input;
        if not instance(i,ZZ) or (algebraInput and i < 0) or not instance(v,Vector) then
            error "expected a homological degree and vector written as i => v";
        if module v =!= C_i then error "vector does not belong to the specified complex term";
        parent := (module v).cache;
        if ((C_i).cache.cache =!= parent.cache and parent#?"AInfinityOperationZeroDegree"
            and parent#"AInfinityOperationZeroDegree" != i)
            or (degreesByParent#?(parent.cache) and degreesByParent#(parent.cache) != i) then
            error "specified degree disagrees with the vector's homological degree";
        return (i,v));
    if algebraInput and (instance(input,Number) or instance(input,RingElement)) then (
        if instance(input,RingElement) and ring input =!= ring C then
            error "expected a scalar in the base ring";
        return (0,promote(input,ring C) * (C_0)_0));
    if not instance(input,Vector) then error(if algebraInput then
        "expected an algebra vector or a base-ring scalar" else "expected a vector from the module complex");
    M := module input;
    -- Cache identity distinguishes separate copies with equal presentations.
    if degreesByParent#?(M.cache.cache) then return (degreesByParent#(M.cache.cache),input);
    if M.cache#?"AInfinityOperationZeroDegree" then (
        j := M.cache#"AInfinityOperationZeroDegree";
        if M === C_j then return (j,input));
    candidates := select(toList(min C..max C),i -> C_i === M);
    if #candidates == 1 then return (first candidates,input);
    if #candidates == 0 then error "vector is not from a term of the underlying complex";
    error "ambiguous homological degree: use (complex A)_i to obtain the term, or specify i => v")

operationOutput = (C,i,v) -> (
    M := C_i;
    -- Outside the support of a bounded complex, C_i is a fresh zero module
    -- on every lookup. Remember which graded zero this computation produced.
    if i < min C or i > max C then M.cache#"AInfinityOperationZeroDegree" = i;
    if (module v).cache.cache === M.cache.cache then v
    else vector map(M,source(v#0),v#0))
