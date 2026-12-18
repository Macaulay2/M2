-- Attach one ordered branch at each input of a suspended vertex. Branches
-- have degree zero, so their tensor product introduces no further sign.
attachTransferBranches = (terms,vertex,choices,maxArity) -> (
    local visit;
    visit = (j,word,maps) -> (
        if j == #choices then (
            f := vertex * tensor maps;
            if f != 0 then terms#word = if terms#?word then terms#word + f else f)
        else scan(choices#j,(degs,f) -> (
            if #word+#degs+(#choices-j-1) <= maxArity then
                visit(j+1,word|degs,append(maps,f)))));
    visit(0,{},{}))

-- B is the suspended source. V, i, p and h use ordinary degrees.
-- Each accumulated tree can terminate in a product under p or in a
-- component of the inclusion under h. The latter lands in the source
-- algebra, so it can reach above the top of the target algebra.
transferAlgebraData = (B,V,includeMap,projectMap,edgeHomotopy,limit,order,unitOrder,
        branchTop,branchOrder,branchUnits,leafTop) -> (
    products := new MutableHashTable;
    branches := new MutableHashTable;
    withUnits := unitOrder >= 2 or branchUnits;
    minInput := if withUnits then 0 else 1;
    for j from minInput to min(leafTop,max V) do (
        inc := includeMap j;
        if inc != 0 then branches#(j+1) = {({j},inc)});
    maxArity := max(order,unitOrder,branchOrder);
    if maxArity < 2 then return (hashTable {},branches);
    vertexTop := max(limit,branchTop-1);
    vertices := new MutableHashTable from select(pairs B#"mm",(k,m) ->
        #k >= 2 and #k <= maxArity and sum k <= vertexTop+2 and m != 0);
    -- The shifted scalar has degree one. Its right action on an element
    -- of unshifted degree j is (-1)^j times scalar multiplication.
    unitProducts := new MutableHashTable;
    if withUnits then (
        S := (B#"ring")^1;
        for j from 0 to min(vertexTop,max B#"natural"-1) do (
            M := if j == 0 then S else (B#"natural")_(j+1);
            if M == 0 then continue;
            vertices#{1,j+1} = map(M,S**M,id_M);
            vertices#{j+1,1} = (-1)^j * map(M,M**S,id_M)));
    byWeight := partition(sum,keys vertices);

    -- Group branches by their suspended output degree, the sum of the
    -- suspended leaf degrees. The words themselves use ordinary degrees.
    for w in sort keys byWeight do (
        terms := new MutableHashTable;
        for k in byWeight#w do (
            if not all(k,d -> branches#?d) then continue;
            attachTransferBranches(terms,vertices#k,apply(k,d -> branches#d),maxArity));
        output := w-2;
        extensions := for word in sort keys terms list (
            m := terms#word;
            if m == 0 then continue;
            positive := min word > 0;
            rootOrder := if positive then order else unitOrder;
            if output <= limit and #word <= rootOrder then (
                result := (projectMap output) * m;
                if result != 0 then (
                    sign := (-1)^(#word + sum(#word,j -> word#j*(#word-j-1)));
                    result = sign * result;
                    if positive then products#word = result
                    else if #word == 2 then unitProducts#word = result
                    else error("transferred higher product has a nonzero component on the scalar unit at ",toString word)));
            -- A further algebra vertex needs another algebra input.
            -- A module vertex can instead act on its module leaf directly.
            forProduct := #word < max(order,unitOrder) and output+1+minInput <= limit;
            forModule := #word <= branchOrder and output+1 <= branchTop;
            if not forProduct and not forModule then continue;
            -- Suspending the algebra negates d and h; the bar perturbation
            -- therefore attaches +h along an internal algebra edge.
            next := (edgeHomotopy output) * m;
            if next == 0 then continue;
            (word,next));
        if #extensions > 0 then branches#w = (if branches#?w then branches#w else {}) | extensions);
    if unitOrder >= 2 then for j from 0 to min(limit,max V) do (
        M := V_j;
        if M == 0 then continue;
        for word in unique {{0,j},{j,0}} do (
            action := map(M,tensor apply(word,s -> V_s),id_M);
            if not unitProducts#?word or unitProducts#word != action then
                error("transferred binary product does not give the scalar unit action at ",toString word)));
    (new HashTable from products,branches))
