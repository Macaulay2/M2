homotopyTransfer = method(Options => {LengthLimit => infinity, TensorOrder => infinity})
checkTransferOptions := (o,moduleSource) -> (
    if o.LengthLimit =!= infinity and not instance(o.LengthLimit,ZZ) then
        error "LengthLimit must be an integer or infinity";
    if not moduleSource and o.LengthLimit < 0 then error "an algebra LengthLimit must be nonnegative";
    if o.TensorOrder =!= infinity and (not instance(o.TensorOrder,ZZ) or o.TensorOrder < 1) then
        error "TensorOrder must be a positive integer or infinity")

checkTransferEquivalence := E -> (
    if not isWellDefined E#"structure" then error "source A-infinity structure is not well-defined";
    normalized := isNormalizedContraction E;
    if not normalized and not isWellDefined E then error "invalid homotopy equivalence";
    normalized)

-- When a module accompanies the algebra, compute the inclusion branches
-- and the algebra products in the same recursion.
transferStructures := (E,o,normalized,moduleData) -> (
    A := E#"structure";
    shifted := class A === SAInfAlg;

    -- Work in ordinary homological degrees. Suspension negates both d and h.
    offset := if shifted then 1 else 0;
    V := if shifted then (target E)[1] else target E;
    inc := j -> (E#"i")_(j+offset);
    proj := j -> (E#"p")_(j+offset);
    hom := j -> (-1)^offset * (E#"h")_(j+offset);
    Q := ring V;
    if V_0 != Q^1 or any(min V..-1,j -> V_j != 0) then
        error "a unital AInfAlg target must be nonnegative with the scalar module in degree zero";
    sourceThrough := E#"sourceThrough" - offset;
    targetThrough := E#"targetThrough" - offset;
    top := max V;
    -- A genuine source ending earlier contributes zeros. A cutoff equal
    -- to the target top still leaves the top homotopy identity undecided.
    through := min(targetThrough, if sourceThrough <= top then sourceThrough else infinity);
    if through < infinity or o.LengthLimit < top then through = min(through,o.LengthLimit);
    if through < 0 then error "the equivalence does not reach the scalar unit";
    visible := min(top,through);
    productThrough := knownBound(A,"AInfinityCheckLimit") + 1 - offset;
    productTop := min(visible,productThrough);
    checkLimit := min(through-1,if productThrough <= top then productThrough-1 else infinity);
    inputOrder := knownBound(A,"AInfinityCheckOrder");
    maxOrder := (productTop+2)//2;
    order := min(o.TensorOrder,inputOrder,maxOrder);
    -- At an odd genuine top the final Stasheff identity can have one
    -- more input than any nonzero product. Check it on a complete source.
    checkOrder := min(if o.TensorOrder < maxOrder then o.TensorOrder else infinity,
        if inputOrder < (productTop+3)//2 then inputOrder else infinity);
    strictUnit := normalized and inc(0) == id_(Q^1) and proj(0) == id_(Q^1) and hom(0) == 0;
    unitOrder := if strictUnit then 0 else min(productTop+2,max(2,checkOrder));
    B := if shifted then A else sAInfAlg A;
    local moduleWindow;
    moduleUnits := 0;
    branchTop := -1;
    branchOrder := 0;
    if moduleData =!= null then (
        (EM,optsM,normalizedM) := moduleData;
        originalBase := EM#"structure"#"algebra";
        -- An inclusion on k algebra inputs lands one degree above its
        -- root product in the source. Genuine target zeros do not bound it.
        branchThrough := min(sourceThrough,productThrough+1,
            knownBound(originalBase,"AInfinityResolutionThrough")-offset);
        moduleWindow = moduleTransferWindow(EM,optsM,branchThrough,inputOrder,checkLimit,checkOrder);
        moduleUnits = moduleUnitOrder(moduleWindow,strictUnit and normalizedM);
        branchTop = min((moduleWindow#"actionBounds")#1,moduleWindow#"productTop"-moduleWindow#"lo");
        branchOrder = max(moduleUnits,moduleWindow#"order")-1);
    (products,branches) := transferAlgebraData(B,V,inc,proj,hom,productTop,order,unitOrder,
        branchTop,branchOrder,moduleUnits >= 2,visible);

    positive := if visible == 0 then complex(Q^0,Base=>1)
        else complex(for j from 1 to visible list V_j,Base=>1);
    unary := for j from 2 to visible list {j} => V.dd_j;
    d := if visible == 0 then map(Q^1,Q^0,0) else V.dd_1;
    X := aInfAlg(Q,positive,hashTable(join(unary,pairs products)),d);
    X.cache#"AInfinityLimit" = visible;
    X.cache#"AInfinityOrder" = order;
    if through < infinity then X.cache#"AInfinityResolutionThrough" = through;
    X = setCheckBounds(X,checkOrder,checkLimit);
    for k in {"AInfinityPresentedRing","AInfinityModelPoint"} do
        if A#?cache and A.cache#?k then X.cache#k = A.cache#k;
    if shifted then X = sAInfAlg X;
    if not isWellDefined X then error "transferred A-infinity operations failed the well-definedness check";
    if moduleData === null then return X;
    moduleResult := transferModuleStructure(moduleData#0,X,moduleWindow,moduleUnits,(inc 0)_(0,0),branches);
    (X,moduleResult))

homotopyTransfer HomotopyEquivalence := o -> E -> (
    A := E#"structure";
    moduleSource := member(class A,{AInfMod,SAInfMod});
    checkTransferOptions(o,moduleSource);
    normalized := checkTransferEquivalence E;
    if moduleSource then (
        window := moduleTransferWindow(E,o,infinity,infinity,infinity,infinity);
        transferModuleStructure(E,A#"algebra",window,moduleUnitOrder(window,normalized),1_(ring target E),null))
    else transferStructures(E,o,normalized,null))

pairedTransferLimit := v -> (
    if not instance(v,List) then (v,v)
    else if #v == 2 then toSequence v else error "expected two limits in algebra, module order")

homotopyTransfer(HomotopyEquivalence,HomotopyEquivalence) := Sequence => o -> (EA,EM) -> (
    A := EA#"structure";
    F := EM#"structure";
    if not ((class A === AInfAlg and class F === AInfMod)
        or (class A === SAInfAlg and class F === SAInfMod)) then
        error "expected an algebra equivalence followed by a module equivalence in the same convention";
    old := F#"algebra";
    -- Independent DG conversions can use different windows of the same
    -- differential and basis. Arbitrary typed algebras must agree as structures.
    if not compatibleTransferSources(A,old) then
        error "the module is over a different source algebra";
    (la,lm) := pairedTransferLimit o.LengthLimit;
    (ra,rm) := pairedTransferLimit o.TensorOrder;
    optsA := new OptionTable from {LengthLimit=>la,TensorOrder=>ra};
    optsM := new OptionTable from {LengthLimit=>lm,TensorOrder=>rm};
    checkTransferOptions(optsA,false);
    checkTransferOptions(optsM,true);
    normalized := checkTransferEquivalence EA;
    normalizedM := checkTransferEquivalence EM;
    transferStructures(EA,optsA,normalized,(EM,optsM,normalizedM)))
