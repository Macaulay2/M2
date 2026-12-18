-- Two independent DG conversions may stop at different degrees. Their
-- common DG source identifies the coordinates, including on presented
-- pieces. The actual operations must agree wherever both are known.
compatibleTransferSources = (A,B) -> (
    if class A =!= class B or A#"ring" =!= B#"ring" then return false;
    if A === B or A == B then return true;
    provenance := if A#?cache and A.cache#?"AInfinityScalarOrigin" then "AInfinityScalarOrigin" else "AInfinityDGSource";
    if not all({A,B},X -> X#?cache and X.cache#?provenance)
        or A.cache#provenance =!= B.cache#provenance then return false;
    C := A#"natural"; V := B#"natural";
    shifted := class A === SAInfAlg;
    firstPositive := if shifted then 2 else 1;
    top := min(max(max C,max V),knownBound(A,"AInfinityResolutionThrough"),
        knownBound(B,"AInfinityResolutionThrough"));
    if any(firstPositive..top,j -> C_j =!= V_j) then return false;
    if firstPositive <= top and A#"d" != B#"d" then return false;
    order := min(knownBound(A,"AInfinityCheckOrder"),knownBound(B,"AInfinityCheckOrder"));
    productTop := min(top,knownBound(A,"AInfinityCheckLimit")+1,knownBound(B,"AInfinityCheckLimit")+1);
    visible := X -> hashTable select(pairs X#"mm",(k,f) -> max k <= top and
        (#k == 1 or (#k <= order and sum k + (if shifted then -1 else #k-2) <= productTop)));
    compareMults(visible A,visible B))
