-- The rightmost branch ends in the single module input. All branches to
-- its left use the algebra inclusion. The suspended module differential is
-- still d, so the bar perturbation attaches -h along a module edge.
moduleTransferActions := (F,E,limit,order,unitOrder,algebraBranches,branchThrough) -> (
    shifted := class F === SAInfMod;
    scalarDegree := if shifted then 1 else 0;
    A := F#"algebra"#"natural";
    M := F#"natural";
    V := target E;
    maxArity := max(order,unitOrder);
    if maxArity < 2 then return hashTable {};
    -- Only algebra arguments are suspended. A word of weight w has its
    -- module operation in degree w-1, and its extension by -h in degree w.
    weight := k -> sum k + (if shifted then 0 else #k-1);
    sign := k -> if shifted then 1
        else (-1)^(sum(#k-1,j -> k#j*(#k-2-j)));
    vertices := new MutableHashTable from select(pairs F#"mm",(k,f) ->
        #k >= 2 and #k <= maxArity and weight k <= limit+1 and f != 0);
    if unitOrder >= 2 then for j from min M to min(max M,limit) do (
        if M_j != 0 then vertices#{scalarDegree,j} = map(M_j,(ring M)^1 ** M_j,id_(M_j)));
    byWeight := partition(weight,keys vertices);
    branches := new MutableHashTable;
    for j from min V to min(limit,max V) do (
        i := (E#"i")_j;
        if i != 0 then branches#j = {({j},i)});
    -- An algebra inclusion branch on ordinary degrees (t_1,...,t_l)
    -- has suspended output sum(t_i+1). Convert its word to this module's
    -- convention once. With a fixed algebra each inclusion is the identity.
    algebraChoices := new MutableHashTable;
    for t in unique flatten apply(keys vertices,k -> drop(k,-1)) do (
        d := t + (if shifted then 0 else 1);
        algebraChoices#t = if algebraBranches === null then (
            T := if t == scalarDegree then (ring V)^1 else A_t;
            {({t},id_T)})
            else if not algebraBranches#?d then {}
            else if shifted then apply(algebraBranches#d,(word,f) -> (apply(word,j -> j+1),f))
            else algebraBranches#d);
    actions := new MutableHashTable;
    unitActions := new MutableHashTable;
    for w in sort keys byWeight do (
        terms := new MutableHashTable;
        output := w-1;
        for k in byWeight#w do (
            j := last k;
            if not branches#?j then continue;
            -- The algebra prefix has ordinary weight output - |v|, where
            -- v is the last (module) leaf. A missing algebra branch above
            -- that bound would make even a partial sum of trees unreliable.
            suffixes := if branchThrough === infinity then branches#j else
                select(branches#j,(word,f) -> output-last word <= branchThrough);
            choices := append(apply(drop(k,-1),t -> algebraChoices#t),suffixes);
            if any(choices,L -> #L == 0) then continue;
            attachTransferBranches(terms,sign k * vertices#k,choices,maxArity));
        extensions := for word in keys terms list (
            f := terms#word;
            if f == 0 then continue;
            result := (E#"p")_output * f;
            if result != 0 then (
                if member(scalarDegree,drop(word,-1)) then (
                    if #word == 2 then unitActions#(last word) = result
                    else if #word <= unitOrder then error(
                        "transferred higher module action has a nonzero component on the scalar unit at ",toString word))
                else if #word <= order then actions#word = sign word * result);
            if #word >= maxArity or w > limit then continue;
            extension := -(E#"h")_output * f;
            if extension == 0 then continue;
            (word,extension));
        if #extensions > 0 then branches#w = (if branches#?w then branches#w else {}) | extensions);
    if unitOrder >= 2 and branchThrough >= 0 then for j from min V to min(limit,max V) do (
        if V_j != 0 and (not unitActions#?j or unitActions#j != map(V_j,(ring V)^1 ** V_j,id_(V_j))) then
            error("transferred binary module action does not give the scalar unit action in degree ",toString j));
    new HashTable from actions)

-- The module complex keeps its own window. Its higher actions can have
-- a shorter certified range when the acting algebra or its inclusion is partial.
moduleTransferWindow = (E,o,branchThrough,branchOrder,baseCheckLimit,baseCheckOrder) -> (
    F := E#"structure";
    V := target E;
    top := max V;
    sourceThrough := E#"sourceThrough";
    through := min(E#"targetThrough",if sourceThrough <= top then sourceThrough else infinity);
    if through < infinity or o.LengthLimit < top then through = min(through,o.LengthLimit);
    visible := min(top,through);
    lo := min(min V,visible);
    inherited := moduleActionBounds F;
    actionThrough := min(through,inherited#0);
    branchThrough = min(branchThrough,inherited#1);
    productTop := min(visible,actionThrough);
    -- Identities range over all input degrees, including the lowest module
    -- term. An individual action on a higher term can be known farther.
    verifiedThrough := min(knownBound(F,"AInfinityCheckLimit")+1,actionThrough,
        branchThrough+lo,baseCheckLimit+lo+2);
    checkLimit := min(through-1,if verifiedThrough <= top then verifiedThrough-1 else infinity);
    maxOrder := max(1,(productTop-lo+3)//2);
    actionOrder := min(if o.TensorOrder < maxOrder then o.TensorOrder else infinity,
        inherited#2,branchOrder+1);
    order := min(actionOrder,maxOrder);
    identityOrder := min(knownBound(F,"AInfinityCheckOrder"),actionOrder,baseCheckOrder+1);
    checkOrder := if identityOrder < (productTop-lo+4)//2 then identityOrder else infinity;
    hashTable {"lo"=>lo,"visible"=>visible,"through"=>through,"productTop"=>productTop,
        "checkLimit"=>checkLimit,"order"=>order,"checkOrder"=>checkOrder,
        "actionBounds"=>{actionThrough,branchThrough,actionOrder}})

moduleUnitOrder = (window,strictUnit) -> (
    if strictUnit then 0 else min(window#"productTop"-window#"lo"+2,max(2,(window#"actionBounds")#2)))

transferModuleStructure = (E,baseAlgebra,window,unitOrder,unitScalar,algebraBranches) -> (
    F := E#"structure";
    V := target E;
    lo := window#"lo";
    visible := window#"visible";
    through := window#"through";
    order := window#"order";
    C := complex(for j from lo to visible list V_j,Base=>lo);
    -- The scalar action is implicit even above a higher-action cutoff.
    if any(lo..visible,j -> unitScalar * (E#"p")_j*(E#"i")_j != id_(V_j)) then
        error "transferred binary module action does not give the scalar unit action";
    bounds := window#"actionBounds";
    actions := moduleTransferActions(F,E,window#"productTop",order,unitOrder,algebraBranches,bounds#1);
    unary := for j from lo+1 to visible list {j} => V.dd_j;
    explicitBounds := if algebraBranches === null and not F.cache#?"AInfinityActionBounds" then null else bounds;
    X := typedModuleWithBounds(class F,baseAlgebra,C,hashTable join(unary,pairs actions),
        options aInfMod,true,explicitBounds);
    X.cache#"AInfinityOrder" = order;
    if through < infinity then X.cache#"AInfinityResolutionThrough" = through;
    X = setCheckBounds(X,min(window#"checkOrder",knownBound(X,"AInfinityCheckOrder")),
        min(window#"checkLimit",knownBound(X,"AInfinityCheckLimit")));
    for k in {"AInfinityPresentedRing","AInfinityModelPoint"} do
        if F#?cache and F.cache#?k then X.cache#k = F.cache#k;
    if not isWellDefined X then error "transferred A-infinity module failed the well-definedness check";
    X)
