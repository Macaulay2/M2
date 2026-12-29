HomotopyEquivalence = new Type of HashTable

source HomotopyEquivalence := Complex => E -> E#"complex"
target HomotopyEquivalence := Complex => E -> E#"target"

net HomotopyEquivalence := E -> (
    bound := (side,n) -> if n === infinity then "bounded " | side
        else side | " terms through degree " | toString n;
    net("HomotopyEquivalence (" | bound("source",E#"sourceThrough") | ", " |
        bound("target",E#"targetThrough") | ")"))

equivalenceLimit := n -> n === infinity or instance(n,ZZ)
structureLimit := A -> if A#?cache and A.cache#?"AInfinityResolutionThrough"
    then A.cache#"AInfinityResolutionThrough" else infinity

-- Check the R-linear maps themselves, including descent through module
-- relations. A homotopy has degree +1 and need not commute with d.
equivalenceMapValid := (f,X,Y,s) -> (
    instance(f,ComplexMap) and degree f === s and
    source f == X and target f == Y and
    all(pairs f.map,(j,g) -> instance(j,ZZ) and min X <= j and j <= max X
        and instance(g,Matrix) and source g == X_j and target g == Y_(j+s)
        and isWellDefined g))

equivalenceDataValid = E -> (
    if not all({"structure","complex","target","p","i","h","k","sourceThrough","targetThrough"},
        k -> E#?k) then return false;
    A := E#"structure";
    C := E#"complex";
    V := E#"target";
    if not member(class A,{AInfAlg,SAInfAlg,AInfMod,SAInfMod}) or
        not instance(C,Complex) or not instance(V,Complex) or ring C =!= ring V or
        not equivalenceLimit E#"sourceThrough" or not equivalenceLimit E#"targetThrough" or
        E#"sourceThrough" > structureLimit A or C != complex A then return false;
    -- Complexes checks d^2 and the endpoints. Check descent of the
    -- differentials too, since the target may contain presented modules.
    validComplex := X -> isWellDefined X and all(values X.dd.map,isWellDefined);
    validComplex C and (V === C or validComplex V) and
    equivalenceMapValid(E#"p",C,V,0) and equivalenceMapValid(E#"i",V,C,0) and
    equivalenceMapValid(E#"h",C,C,1) and equivalenceMapValid(E#"k",V,V,1))

homotopyEquivalence = method(TypicalValue => HomotopyEquivalence,
    Options => {Check => true, SourceLimit => infinity, TargetLimit => infinity})
homotopyEquivalence(AInfAlg,Complex,List,List) :=
homotopyEquivalence(SAInfAlg,Complex,List,List) :=
homotopyEquivalence(AInfMod,Complex,List,List) :=
homotopyEquivalence(SAInfMod,Complex,List,List) := HomotopyEquivalence => o -> (A,V,maps,homotopies) -> (
    if not instance(o.Check,Boolean) then error "Check must be a Boolean";
    if not equivalenceLimit o.SourceLimit or not equivalenceLimit o.TargetLimit then
        error "expected integer homological degree limits or infinity";
    if #maps != 2 or #homotopies != 2 or not all(join(maps,homotopies),f -> instance(f,ComplexMap)) then
        error "expected two chain maps {p,i} and two degree-one maps {h,k}";
    s := structureLimit A;
    if o.SourceLimit =!= infinity and o.SourceLimit > s then
        error "SourceLimit exceeds the known degrees of the A-infinity structure";
    E := new HomotopyEquivalence from {
        "structure" => A, "complex" => source maps#0, "target" => V,
        "p" => maps#0, "i" => maps#1, "h" => homotopies#0, "k" => homotopies#1,
        "sourceThrough" => min(s,o.SourceLimit), "targetThrough" => o.TargetLimit};
    if not equivalenceDataValid E then
        error "expected well-defined complexes and module maps with the indicated endpoints and degrees";
    if o.Check then (
        failure := equivalenceFirstFailure E;
        if failure =!= null then error("failed " | failure#1 | " equation in degree " | toString failure#0));
    E)
