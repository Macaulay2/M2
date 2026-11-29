contract(AInfAlg,ZZ,ZZ,ZZ) :=
contract(SAInfAlg,ZZ,ZZ,ZZ) :=
contract(AInfMod,ZZ,ZZ,ZZ) :=
contract(SAInfMod,ZZ,ZZ,ZZ) := HomotopyEquivalence => (A,i,j,n) -> (
    C := complex A;
    (lo,hi) := concentration C;
    through := knownBound(A,"AInfinityResolutionThrough");
    if n <= lo or n > min(hi,through) then error "the requested differential is outside the available degrees";
    D := C.dd_n;
    F := source D;
    G := target D;
    if not isFreeModule F or not isFreeModule G then
        error "contract requires free modules with bases in the two pivot degrees";
    if i < 0 or i >= numgens F then error "source basis index is out of range";
    if j < 0 or j >= numgens G then error "target basis index is out of range";
    u := D_(j,i);
    if not isUnit u then error "selected differential entry is not a unit";

    -- h sends the chosen target vector to the chosen source vector divided
    -- by u. Consequently H D H = H, even if the pivot row or column is dense.
    H := map(F,G,{(i,j) => u^(-1)});
    upper := delete(i,toList(0..<numgens F));
    lower := delete(j,toList(0..<numgens G));
    pUpper := (id_F)^upper;
    iUpper := (id_F-H*D)*(id_F)_upper;
    pLower := (id_G)^lower*(id_G-D*H);
    iLower := (id_G)_lower;
    project := t -> if t == n then pUpper else if t == n-1 then pLower else id_(C_t);
    include := t -> if t == n then iUpper else if t == n-1 then iLower else id_(C_t);

    -- The pivot differential is its Schur complement. Only the three
    -- differentials touching F or G can change.
    V := complex(for t from lo+1 to hi list (
        if t < n-1 or t > n+1 then C.dd_t else project(t-1)*C.dd_t*include(t)),Base=>lo);
    p := map(V,C,project);
    inc := map(C,V,include);
    h := map(C,C,hashTable{n-1=>H},Degree=>1);
    k := map(V,V,0,Degree=>1);
    homotopyEquivalence(A,V,{p,inc},{h,k},TargetLimit=>through))
