

-- tensor product of two completely reducible homogeneous bundles
tensorProduct (HomogeneousVectorBundle, HomogeneousVectorBundle) := (E1,E2) -> (
    if not (E1#"underlyingVariety" == E2#"underlyingVariety") then error "expected vector bundles on the same variety";
    X := E1#"underlyingVariety";
    T := new MutableHashTable;
    for i from 0 to #(E1#"weights")-1 do (
        for j from 0 to #(E2#"weights")-1 do (
            c := (E1#"multiplicities")#i * (E2#"multiplicities")#j;
            for p in tensorWeights((E1#"weights")#i, (E2#"weights")#j, X) do (
                (w, m) := p;
                T#w = (if T#?w then T#w else 0) + m * c;
                );
            );
        );
    homogeneousVectorBundle(keys T, values T, X)
    )

-- summands (weight, multiplicity) of E_t1 (x) E_t2 for single weights t1, t2.
-- Writing t = a + l, with a the Levi part (zero on the marked nodes) and l
-- the line bundle part, E_t1 (x) E_t2 = (E_a1 (x) E_a2) (x) L(l1 + l2): the
-- decomposition only depends on (a1, a2), and is cached on X for them.
tensorWeights = (t1,t2,X) -> (
    P := X#"parabolicSubgroup";
    R := X#"rootSystem";
    a1 := (toGlobalWeights(toParabolicWeights({t1},P),P))#0;
    a2 := (toGlobalWeights(toParabolicWeights({t2},P),P))#0;
    key := ("tensorLevi", sort {entries a1, entries a2});
    if not X.cache#?key then (
        E := tensorProductIrreducible(homogeneousVectorBundle({a1},{1},X), homogeneousVectorBundle({a2},{1},X));
        X.cache#key = apply(E#"weights", E#"multiplicities", (w,m) -> (entries w, m));
        );
    shift := entries(t1 - a1) + entries(t2 - a2);
    apply(X.cache#key, p -> (weight(R, p#0 + shift), p#1))
    )

-- tensor product of two irreducible bundles
tensorProductIrreducible = (E1,E2) -> (
    X := E1#"underlyingVariety";
    RP := E1#"rootSystem";
    T := new MutableHashTable;
    Ttemp := new MutableHashTable;
    R := X#"rootSystem";
    LX := sort toList ((set toList(1..rank R)) - ((X#"parabolicSubgroup")#"parabolic")); 
    if rank(E2) < rank(E1) then ( -- make sure that E1 is the one of lower rank
        E := E1;
        E1 = E2;
        E2 = E;
        );
    if rank(E1) == 1 then return homogeneousVectorBundle(apply(E2#"weights", l -> l + (E1#"weights")#0), E2#"multiplicities",X);
    l1 := (E1#"parabolicWeights")#0;
    l2 := (E2#"parabolicWeights")#0;
    Ttemp = tensorProduct(l1,l2,RP);
    Ttemp = new HashTable from Ttemp;
    d := (rank(E2)*chern(1,E1) + rank(E1)*chern(1,E2))/(rank(E1)*rank(E2));
    -- this d must be the SLOPE of every summand that I compute with the representations
    S := slopeMatrix X;
    for t in keys Ttemp do (
        t0 := (toGlobalWeights({t},X#"parabolicSubgroup"))#0;
        c := lift(d - S * sub(vector entries t0, QQ),ZZ);
        l' := weight(R,mixWeights(t,entries c,LX));
        if T#?(l') then T#(l') = T#(l') + Ttemp#t
        else T#(l') = Ttemp#t;
        );
    T = new HashTable from T;
    homogeneousVectorBundle(apply(keys T, t -> weight(R,entries t)), values T, X)
    )

-- tensor product of a completely reducible bundle with a filtration
tensorProduct (FiltrationBundle, HomogeneousVectorBundle) := (F,E) -> (
    X := E#"underlyingVariety";
    return filtrationBundle(apply(F#"factors", f -> f*E),X);
    )

tensorProduct (HomogeneousVectorBundle, FiltrationBundle) := (E,F) -> (
    X := E#"underlyingVariety";
    return filtrationBundle(apply(F#"factors", f -> f*E),X);
    )

-- tensor product of two filtrations F1={E_j^1} F2={E_j^2}
-- the intermediate factors are sum_{k = a+b}E_a^1*E_b^2
tensorProduct (FiltrationBundle, FiltrationBundle) := (F1,F2) -> (
    X := F1#"underlyingVariety";
    L1 := F1#"factors";
    L2 := F2#"factors";
    n := #L1+#L2-2;
    L1 = L1 | toList(n-#L1+1 : homogeneousVectorBundle({},{},X));
    L2 = L2 | toList(n-#L2+1 : homogeneousVectorBundle({},{},X));
    L := for k from 0 to n list (
        C := compositions(2,k);
        sum for c in C list L1#(first c) * L2#(last c)
        );   
    return filtrationBundle(L,X);
    )
    

-- tensor product of more than two bundles
tensorProduct List := S -> (
    E := S#0;
    for i from 1 to length S -1 do (
        E = tensorProduct(E,S#i);
        );
    E
    )

HomogeneousVectorBundle * HomogeneousVectorBundle := (E1,E2) -> tensorProduct(E1,E2)    

FiltrationBundle * HomogeneousVectorBundle := (E1,E2) -> tensorProduct(E1,E2)    

HomogeneousVectorBundle * FiltrationBundle := (E1,E2) -> tensorProduct(E1,E2)    

FiltrationBundle * FiltrationBundle := (E1,E2) -> tensorProduct(E1,E2)    



-- direct sum of two vector bundles
HomogeneousVectorBundle + HomogeneousVectorBundle := (E1,E2) -> (
    if not (E1#"underlyingVariety" == E2#"underlyingVariety") then error "expected vector bundles on the same variety";
    -- tally of the irreducible summands: weight => multiplicity
    toTally := E -> new Tally from apply(E#"weights", E#"multiplicities", (w,m) -> w => m);
    T := toTally E1 + toTally E2;
    homogeneousVectorBundle(keys T, values T, E1#"underlyingVariety")
    )

-- the last factor is the direct sum of E and the last factor of F
HomogeneousVectorBundle + FiltrationBundle := (E,F) -> (
    if not (E#"underlyingVariety" == F#"underlyingVariety") then error "expected vector bundles on the same variety";
    S := drop(F#"factors",-1);
    S = S | {last F#"factors" + E};
    filtrationBundle(S,E#"underlyingVariety")
    )
    
FiltrationBundle + HomogeneousVectorBundle := (F,E) -> (E + F)

-- caveat: this filtration construction is asymmetric
FiltrationBundle + FiltrationBundle := (F1,F2) -> (
    if not (F1#"underlyingVariety" == F2#"underlyingVariety") then error "expected vector bundles on the same variety";
    S1 := drop(F1#"factors",-1);
    S2 := drop(F2#"factors",-1);
    S := S1 | S2 | {last F1#"factors" + last F2#"factors"};
    filtrationBundle(S,F1#"underlyingVariety")
    )

-------------------------- symmetric power -------------------------------------------------------------------------

-- symmetric power of a completely reducible vector bundle
symmetricPower (ZZ,HomogeneousVectorBundle) := (n,E) -> (
    X := E#"underlyingVariety";
    r := rank E;
    R := X#"rootSystem";
    S := homogeneousVectorBundle({},{},X);
    RP := E#"rootSystem";
    Ttemp := new MutableHashTable;
    T := new MutableHashTable;
    LX := sort toList ((set toList(1..rank X#"rootSystem")) - ((X#"parabolicSubgroup")#"parabolic")); 
    if n == 1 then return E;
    if n == 0 then return structureSheaf X;
    if r == 1 then return tensorProduct(toList apply(1..n, i -> E));
    if E#"irreducible" then (
        l := (E#"parabolicWeights")#0;
        if rank RP == 0 then Ttemp = new HashTable from {(l,1)} -- case of the complete flag
        else Ttemp = new HashTable from symmetricPower(n,l,RP);
        d := binomial(r+n-1,n-1)*chern(1,E)/binomial(r+n-1,n); 
        for t in keys Ttemp do (
            E' := homogeneousVectorBundle(toGlobalWeights({t},X#"parabolicSubgroup"),{1},X);
            c := lift(d-chern(1,E')/rank(E'),ZZ);
            l' := weight(R,mixWeights(t,entries c,LX));
            T#l' = Ttemp#t; 
            );
        T = new HashTable from T;
        E' := homogeneousVectorBundle(apply(keys T, t -> weight(R,entries t)), values T, X);
        return E';
        )
    else if #(E#"weights") == 1 then (
        m := (E#"multiplicities")#0;
        E' = homogeneousVectorBundle(E#"weights",{1},X);
        L := apply(partitions(n,m), k -> conjugate k);
        ListBundles := new MutableHashTable from {};
        listSym := multipleSymmetricPower(n,E');
        for l in L do (
            l' := join(toList l, m - #l : 0);
            ListBundles#(l') = tensorProduct (apply(l', i -> listSym#i));
            );
        ListBundles = new HashTable from ListBundles;
        M := kunnethPartitions(n,m);
        M = new HashTable from (tally M);
        for g in keys M do (
            for i from 1 to M#g do (
                S = S + ListBundles#g;
                );
            );	
        return S;
        )
    else (
        k := #(E#"weights");
        L = compositions(k,n);
        ListBundles = new MutableHashTable from {};
        listSym = for i from 0 to k-1 list (
            multipleSymmetricPower(n,homogeneousVectorBundle({(E#"weights")#i},{(E#"multiplicities")#i},X))
            );
        for l in L do (
            ListBundles#l = tensorProduct (toList apply(0..#l-1, i -> (listSym#i)#(l#i)));
            );
        ListBundles = new HashTable from ListBundles;
        for l in L do (
            S = S + ListBundles#l;
            );	
        return S;
        );
    )

-- returns the list of symmetric powers of B from 0 to k, computed inductively
multipleSymmetricPower = method();
multipleSymmetricPower(ZZ, HomogeneousVectorBundle) := (k,B) -> (
    if k < 0 then error "the power must be a non-negative integer";
    X := B#"underlyingVariety";
    if k == 0 then return {structureSheaf(X)};
    if k == 1 then return {structureSheaf(X),B};
    R := X#"rootSystem";
    S := homogeneousVectorBundle({},{},X);
    RP := B#"rootSystem";
    LX := sort toList ((set toList(1..rank X#"rootSystem")) - ((X#"parabolicSubgroup")#"parabolic")); 
    rB := rank B;
    output := {structureSheaf(X)};
    if B#"irreducible" then (
        l := (B#"parabolicWeights")#0; -- component without line bundle
        -- we build the symmetric powers of B in a smart way
        -- we keep in memory the computations already done
        if rank RP == 0 then Ttemp := apply(k+1, i -> new HashTable from {(l,1)}) -- case of the complete flag
        else Ttemp = multipleSymmetricPowerLie(k, l, RP);
        for i from 1 to k do (
            T := new MutableHashTable;
            d := binomial(rB+i-1,i-1)*chern(1,B)/binomial(rB+i-1,i); 
            -- this d must be the SLOPE of every summand that I compute with the representations
            for t in keys Ttemp#i do (
                B' := homogeneousVectorBundle(toGlobalWeights({t},X#"parabolicSubgroup"),{1},X);
                c := lift(d-chern(1,B')/rank(B'),ZZ);
                l' := weight(R,mixWeights(t,entries c,LX));
                if T#?(l') then T#(l') = T#(l') + (Ttemp#i)#t
                else T#(l') = (Ttemp#i)#t;
                );
            T = new HashTable from T;
            B' := homogeneousVectorBundle(apply(keys T, t -> weight(R,entries t)), values T, X);
            output = output | {B'};
            );
        return output;
        );
    -- non-irreducible case
    m := B#"multiplicities";
    M := B#"parabolicWeights";
    M' := B#"weights";
    result := new HashTable from pack (mingle (M,m),2);
    if rank RP == 0 then ( -- case of the complete flag
        result = new HashTable from apply(keys result, l -> (l,apply(k+1, i -> new HashTable from {(l,1)})));
        )
    else (
        result = multipleSymmetricPowerLie(k,result,RP); 
        result = new MutableHashTable from result;
        for v in keys result do (
            result#v = join(result#v, k - #(result#v) + 1 : new HashTable from {});
            );
        result = new HashTable from result;
        );
    len := #M;
    newResult := new MutableHashTable;
    -- case with a single summand
    if len == 1 then (
        m = m#0;
        w := M#0;
        j := 0;
        E := homogeneousVectorBundle({M'#j},{1},X);
        rE := rank E;
        newResult#w = {structureSheaf(X)};
        for i from 1 to k do (
            T := new MutableHashTable;
            S := homogeneousVectorBundle({},{},X);
            if keys(result#w)#i == {} then E' := S;
            if keys(result#w)#i =!= {} then (
                d := binomial(rE+i-1,i-1)*chern(1,E)/binomial(rE+i-1,i); 
                -- this d must be the SLOPE of every summand that I compute with the representations
                for t in keys (result#w)#i do (
                    E' := homogeneousVectorBundle(toGlobalWeights({t},X#"parabolicSubgroup"),{1},X);
                    c := lift(d-chern(1,E')/rank(E'),ZZ);
                    l' := weight(R,mixWeights(t,entries c,LX));
                    if T#?(l') then T#(l') = T#(l') + ((result#w)#i)#t
                    else T#(l') = ((result#w)#i)#t;
                    );
                T = new HashTable from T;
                E' = homogeneousVectorBundle(apply(keys T, t -> weight(R,entries t)), values T, X);
                );
            -- up to here I have turned all the powers of the first bundle into vector bundles
            newResult#w = newResult#w | {E'};
            ListBundles := new MutableHashTable from {};
            L := apply(partitions(i,m), s -> conjugate s);
            for l in L do (
                l' := join(toList l, m - #l : 0);
                ListBundles#(l') = tensorProduct (apply(l', s -> (newResult#w)#s));
                );
            ListBundles = new HashTable from ListBundles;
            N := kunnethPartitions(i,m);
            N = new HashTable from (tally N);
            for g in keys N do (
                for i from 1 to N#g do (
                    S = S + ListBundles#g;
                    );
                );	
            output = output | {S};
            );
        return join(output, k - #output + 1 : homogeneousVectorBundle({},{},X));
        );
    -- case with more than one summand
    powers := {};
    for j from 0 to len -1 do (
        output := {structureSheaf(X)};
        m' := m#j;
        w := M#j;
        E := homogeneousVectorBundle({M'#j},{1},X);
        rE := rank E;
        newResult#w = {structureSheaf(X)};
        for i from 1 to k do (
            T := new MutableHashTable;
            S := homogeneousVectorBundle({},{},X);
            if keys(result#w)#i =!= {} then (
                d := binomial(rE+i-1,i-1)*chern(1,E)/binomial(rE+i-1,i);
                -- this d must be the SLOPE of every summand that I compute with the representations
                for t in keys (result#w)#i do (
                    E' := homogeneousVectorBundle(toGlobalWeights({t},X#"parabolicSubgroup"),{1},X);
                    c := lift(d-chern(1,E')/rank(E'),ZZ);
                    l' := weight(R,mixWeights(t,entries c,LX));
                    if T#?(l') then T#(l') = T#(l') + ((result#w)#i)#t
                    else T#(l') = ((result#w)#i)#t;
                    );
                T = new HashTable from T;
                E' := homogeneousVectorBundle(apply(keys T, t -> weight(R,entries t)), values T, X);
                );
            if keys(result#w)#i == {} then E' = S;
            -- up to here I have turned all the powers of the first bundle into vector bundles
            newResult#w = newResult#w | {E'};
            ListBundles := new MutableHashTable from {};
            L := apply(partitions(i,m'), s -> conjugate s);
            for l in L do (
                l' := join(toList l, m' - #l : 0);
                ListBundles#(l') = tensorProduct (apply(l', s -> (newResult#w)#s));
                );
            ListBundles = new HashTable from ListBundles;
            N := kunnethPartitions(i,m');
            N = new HashTable from (tally N);
            for g in keys N do (
                for i from 1 to N#g do (
                    S = S + ListBundles#g;
                    );
                );	
            output = output | {S};
            );
        powers = powers | {join(output, k - #output + 1 : homogeneousVectorBundle({},{},X))};
        );
    output = {structureSheaf(X),B};
    for j from 2 to k do (
        S := homogeneousVectorBundle({},{},X);
        L := compositions(len,j);
        for l in L do (
            S = S + tensorProduct (apply(toList(0..#l-1), s -> (powers#s)#(l#s)));
            );
        output = output | {S};
        );
    return join(output, k - #output + 1 : {homogeneousVectorBundle({},{},X)});
    )

-------------------------- exterior power ------------------------------------------------------------------------

-- exterior power of a homogeneous bundle
exteriorPower (ZZ,HomogeneousVectorBundle) := o -> (n,E) -> (
    X := E#"underlyingVariety";
    if n == 0 then return structureSheaf(X);
    if n == 1 then return E;
    r := rank E;
    if n == r then return determinant E;
    if n > r then return homogeneousVectorBundle({},{},X);
    if  n > r/2 then return tensorProduct(determinant E,exteriorPower(r-n,dual E));
    R := X#"rootSystem";
    S := homogeneousVectorBundle({},{},X);
    RP := E#"rootSystem";
    Ttemp := new MutableHashTable;
    T := new MutableHashTable;
    LX := sort toList ((set toList(1..rank X#"rootSystem")) - ((X#"parabolicSubgroup")#"parabolic")); 
    if E#"irreducible" then (
        l := (E#"parabolicWeights")#0; -- component without line bundle
        if rank RP == 0 then Ttemp = new HashTable from {(l,1)} -- case of the complete flag
        else Ttemp = new HashTable from exteriorPower(n,l,RP);
        d := binomial(r-1,n-1)*chern(1,E)/binomial(r,n); 
        -- this d must be the SLOPE of every summand that I compute with the representations
        for t in keys Ttemp do (
            E' := homogeneousVectorBundle(toGlobalWeights({t},X#"parabolicSubgroup"),{1},X);
            c := lift(d-chern(1,E')/rank(E'),ZZ);
            l' := weight(R,mixWeights(t,entries c,LX));
            T#(l') = Ttemp#t;
            );
        T = new HashTable from T;
        E' := homogeneousVectorBundle(apply(keys T, t -> weight(R,entries t)), values T, X);
        return E';
        )
    else if #(E#"weights") == 1 then (
        m := (E#"multiplicities")#0;
        E' = homogeneousVectorBundle(E#"weights",{1},X);
        L := apply(partitions(n,m), k -> conjugate k);
        ListBundles := new MutableHashTable from {};
        listExt := multipleExteriorPower(n, E');
        for l in L do (
            l' := join(toList l, m - #l : 0);
            ListBundles#(l') = tensorProduct (apply(toList l, i -> listExt#i));
            );
        ListBundles = new HashTable from ListBundles;
        M := kunnethPartitions(n,m);
        M = new HashTable from (tally M);
        for g in keys M do (
            for i from 1 to M#g do (
                S = S + ListBundles#g;
                );
            );	
        return S;
        )
    else (
        k := #(E#"weights");
        L = compositions(k,n);
        ListBundles = new MutableHashTable from {};
        listExt = for i from 0 to k-1 list (
            multipleExteriorPower(n,homogeneousVectorBundle({(E#"weights")#i},{(E#"multiplicities")#i},X))
            );
        for l in L do (
            ListBundles#l = tensorProduct (apply(toList(0..#l-1), i -> (listExt#i)#(l#i)));
            );
        ListBundles = new HashTable from ListBundles;
        for l in L do (
            S = S + ListBundles#l;
            );	
        return S;
        );
    )



-- inductive function that computes the multiplicities of the partitions in the kunneth formula
kunnethPartitions = method();
kunnethPartitions (ZZ,ZZ) := (n,m) -> (
    if m == 1 then return {{n}};
    memory := {};
    for k from 0 to n do (
        R := kunnethPartitions(n-k,m-1);
        for l in R do (
            memory = memory | {flatten kunnethPartitions(k,1) | flatten l};
            );
        );
    apply(memory, i -> reverse sort i)
    );


-- returns the list of exterior powers of B from 0 to k, computed inductively
multipleExteriorPower = method();
multipleExteriorPower(ZZ, HomogeneousVectorBundle) := (k,B) -> (
    if k < 0 then error "the power must be a non-negative integer";
    X := B#"underlyingVariety";
    if k == 0 then return {structureSheaf(X)};
    if k == 1 then return {structureSheaf(X),B};
    R := X#"rootSystem";
    S := homogeneousVectorBundle({},{},X);
    RP := B#"rootSystem";
    LX := sort toList ((set toList(1..rank X#"rootSystem")) - ((X#"parabolicSubgroup")#"parabolic")); 
    rB := rank B;
    output := {structureSheaf(X)};
    -- we build the exterior powers of B in a smart way
    -- we keep in memory the computations already done
    if B#"irreducible" then (
        l := (B#"parabolicWeights")#0; -- component without line bundle
        if rank RP == 0 then Ttemp := apply(k+1, i -> new HashTable from {(l,1)}) -- case of the complete flag
        else Ttemp = multipleExteriorPowerLie(k, l, RP);
        for i from 1 to min(k, rB) do (
            T := new MutableHashTable;
            d := binomial(rB-1,i-1)*chern(1,B)/binomial(rB,i); 
            -- this d must be the SLOPE of every summand that I compute with the representations
            for t in keys Ttemp#i do (
                B' := homogeneousVectorBundle(toGlobalWeights({t},X#"parabolicSubgroup"),{1},X);
                c := lift(d-chern(1,B')/rank(B'),ZZ);
                l' := weight(R,mixWeights(t,entries c,LX));
                if T#?(l') then T#(l') = T#(l') + (Ttemp#i)#t
                else T#(l') = (Ttemp#i)#t;
                );
            T = new HashTable from T;
            B' := homogeneousVectorBundle(apply(keys T, t -> weight(R,entries t)), values T, X);
            output = output | {B'};
            );
        return join(output, k - #output + 1 : homogeneousVectorBundle({},{},X));
        );
    -- non-irreducible case
    m := B#"multiplicities";
    M := B#"parabolicWeights";
    M' := B#"weights";
    result := new HashTable from pack (mingle (M,m),2);
    if rank RP == 0 then ( -- case of the complete flag
        result = new HashTable from apply(keys result, l -> (l,apply(max(rB+1,k+1), i -> new HashTable from {(l,1)})));
        )
    else (
        result = multipleExteriorPowerLie(k,result,RP); 
        result = new MutableHashTable from result;
        for v in keys result do (
            result#v = join(result#v, k - #(result#v) + 1 : new HashTable from {});
            );
        result = new HashTable from result;
        );
    len := #M;
    newResult := new MutableHashTable;
    -- case with a single summand
    if len == 1 then (
        m = m#0;
        w := M#0;
        j := 0;
        E := homogeneousVectorBundle({M'#j},{1},X);
        rE := rank E;
        newResult#w = {structureSheaf(X)};
        for i from 1 to min(k, rB) do (
            T := new MutableHashTable;
            S := homogeneousVectorBundle({},{},X);
            if keys(result#w)#i =!= {} then (
                d := binomial(rE-1,i-1)*chern(1,E)/binomial(rE,i); 
                -- this d must be the SLOPE of every summand that I compute with the representations
                for t in keys (result#w)#i do (
                    E' := homogeneousVectorBundle(toGlobalWeights({t},X#"parabolicSubgroup"),{1},X);
                    c := lift(d-chern(1,E')/rank(E'),ZZ);
                    l' := weight(R,mixWeights(t,entries c,LX));
                    if T#?(l') then T#(l') = T#(l') + ((result#w)#i)#t
                    else T#(l') = ((result#w)#i)#t;
                    );
                T = new HashTable from T;
                E' := homogeneousVectorBundle(apply(keys T, t -> weight(R,entries t)), values T, X);
                );
            if keys(result#w)#i == {} then E' = S;
            -- up to here I have turned all the powers of the first bundle into vector bundles
            newResult#w = newResult#w | {E'};
            ListBundles := new MutableHashTable from {};
            L := apply(partitions(i,m), s -> conjugate s);
            for l in L do (
                l' := join(toList l, m - #l : 0);
                ListBundles#(l') = tensorProduct (apply(l', s -> (newResult#w)#s));
                );
            ListBundles = new HashTable from ListBundles;
            N := kunnethPartitions(i,m);
            N = new HashTable from (tally N);
            for g in keys N do (
                for i from 1 to N#g do (
                    S = S + ListBundles#g;
                    );
                );	
            output = output | {S};
            );
        return join(output, k - #output + 1 : homogeneousVectorBundle({},{},X));
        );
    -- case with more than one summand
    powers := {};
    for j from 0 to len -1 do (
        output := {structureSheaf(X)};
        m' := m#j;
        w := M#j;
        E := homogeneousVectorBundle({M'#j},{1},X);
        rE := rank E;
        newResult#w = {structureSheaf(X)};
        for i from 1 to k do (
            T := new MutableHashTable;
            S := homogeneousVectorBundle({},{},X);
            if i <= rE and keys(result#w)#i =!= {} then (
                d := binomial(rE-1,i-1)*chern(1,E)/binomial(rE,i);
                -- this d must be the SLOPE of every summand that I compute with the representations
                for t in keys (result#w)#i do (
                    E' := homogeneousVectorBundle(toGlobalWeights({t},X#"parabolicSubgroup"),{1},X);
                    c := lift(d-chern(1,E')/rank(E'),ZZ);
                    l' := weight(R,mixWeights(t,entries c,LX));
                    if T#?(l') then T#(l') = T#(l') + ((result#w)#i)#t
                    else T#(l') = ((result#w)#i)#t;
                    );
                T = new HashTable from T;
                E' := homogeneousVectorBundle(apply(keys T, t -> weight(R,entries t)), values T, X);
                );
            if i > rE or keys(result#w)#i == {} then E' = S;
            -- up to here I have turned all the powers of the first bundle into vector bundles
            newResult#w = newResult#w | {E'};
            ListBundles := new MutableHashTable from {};
            L := apply(partitions(i,m'), s -> conjugate s);
            for l in L do (
                l' := join(toList l, m' - #l : 0);
                ListBundles#(l') = tensorProduct (apply(l', s -> (newResult#w)#s));
                );
            ListBundles = new HashTable from ListBundles;
            N := kunnethPartitions(i,m');
            N = new HashTable from (tally N);
            for g in keys N do (
                for i from 1 to N#g do (
                    S = S + ListBundles#g;
                    );
                );	
            output = output | {S};
            );
        powers = powers | {join(output, k - #output + 1 : homogeneousVectorBundle({},{},X))};
        );
    output = {structureSheaf(X),B};
    for j from 2 to k do (
        S := homogeneousVectorBundle({},{},X);
        L := compositions(len,j);
        for l in L do (
            S = S + tensorProduct (apply(toList (0..#l-1), s -> (powers#s)#(l#s)));
            );
        output = output | {S};
        );
    return join(output, k - #output + 1 : {homogeneousVectorBundle({},{},X)});
    )


-- computes the factors that make up the filtration to compute the wedge power
-- of a list of bundles representing the filtration bundle E1->E->F0
-- this convention is the one Macaulay2 uses for the order of compositions in compositions
-- what it returns is the filtration bundle that has as factors the powers of the factors of E
-- given by compositions(number of factors of E,k)
centralMemberWedge = method();
centralMemberWedge (ZZ,List) := (k,S) -> (
    X := (S#0)#"underlyingVariety";
    C := compositions(length S,k);
    V := homogeneousVectorBundle({},{},X);
    F := apply(C, c -> tensorProduct(for i from 0 to length S - 1 list exteriorPower(c#i,S#i)));
    filtrationBundle(select(F, f -> f != V),X)
    )


-- given A->B->C returns the list {S^kA, S^k-1A B,S^k-2A V^2B,...,A V^k-1B,V^kB} of which V^kC is the coker
-- clearly I am assuming that there is an injective map from A to B
cokernelWedge = method();
cokernelWedge (ZZ,HomogeneousVectorBundle,HomogeneousVectorBundle) := (k,A,B) -> (
    if k < 0 then error "the power must be a non-negative integer";
    X := A#"underlyingVariety";
    R := X#"rootSystem";
    P := X#"parabolicSubgroup";
    LX := sort toList ((set toList(1..rank R)) - (P#"parabolic")); 
    rA := rank A;
    rB := rank B;
    rC := rB - rA;
    if k == 0 then return structureSheaf(X);
    if k == 1 then return {A,B};
    if k > rC then return homogeneousVectorBundle({},{},X);
    if  k > rC/2 then (
        -- I compute the determinant of C (exact, does not depend on the map)
        c := entries (chern(1,B) - chern(1,A));
        P = sort toList P#"parabolic";
        L := {};
        for i from 1 to rank R do (
            if not isMember(i,P) then (
                L = L | {c#0};
                c = drop(c,1);
                )
            else (
                L = L | {0};
                );
            );
        detC := homogeneousVectorBundle({weight(R,L)},{1},X);
        return apply(kernelWedge(rC-k,dual B, dual A), f -> tensorProduct(detC,f));
        );
    -- we build the exterior powers of B in a smart way
    -- we keep in memory the computations already done
    outputB := multipleExteriorPower(k,B);
    outputA := multipleSymmetricPower(k,A);
    comp := compositions(2,k);
    output := {};
    for m in comp do (
        output = output | {tensorProduct(outputA#(m#0),outputB#(m#1))};
        );
    return output;
    )


-- given A->B->C returns the list {V^kB,V^k-1B C,V^k-2B S^2C,..S^kC} of which V^kA is the ker
-- clearly I am assuming that there is a surjective map from B to C
kernelWedge = method();
kernelWedge (ZZ,HomogeneousVectorBundle,HomogeneousVectorBundle) := (k,B,C) -> (
    if k < 0 then error "the power must be a non-negative integer";
    X := B#"underlyingVariety";
    R := X#"rootSystem";
    P := X#"parabolicSubgroup";
    LX := sort toList ((set toList(1..rank R)) - (P#"parabolic")); 
    rB := rank B;
    rC := rank C;
    rA := rB - rC;
    if k == 0 then return structureSheaf(X);
    if k == 1 then return {B,C};
    if k > rA then return homogeneousVectorBundle({},{},X);
    if  k > rA/2 then (
        -- I compute the determinant of A (exact, does not depend on the map)
        c := entries (chern(1,B) - chern(1,C));
        P = sort toList P#"parabolic";
        L := {};
        for i from 1 to rank R do (
            if not isMember(i,P) then (
                L = L | {c#0};
                c = drop(c,1);
                )
            else (
                L = L | {0};
                );
            );
        detA := homogeneousVectorBundle({weight(R,L)},{1},X);
        return apply(cokernelWedge(rA-k,dual B, dual C), f -> tensorProduct(detA,f));
        );
    -- we build the exterior powers of B in a smart way
    -- we keep in memory the computations already done
    outputB := multipleExteriorPower(k,B);
    outputC := multipleSymmetricPower(k,C);
    comp := compositions(2,k);
    output := {};
    for m in comp do (
        output = output | {tensorProduct(outputB#(m#0),outputC#(m#1))};
        );
    return output;
    )
    
    
exteriorPower (ZZ,FiltrationBundle) := o -> (n,E) -> (
    X := E#"underlyingVariety";
    r := rank E;
    if n == 0 then return structureSheaf(X);
    if n == 1 then return E;
    if n > r then return homogeneousVectorBundle({},{},X);
    if n == r then return determinant E;
    if  n > r/2 then return tensorProduct(exteriorPower(r-n,dual E),determinant E);
    centralMemberWedge (n,E#"factors")
    )



multipleExteriorPower(ZZ, FiltrationBundle) := (k,B) -> (
    if k < 0 then error "the power must be a non-negative integer";
    X := B#"underlyingVariety";
    S := B#"factors";
    if k == 0 then return {structureSheaf(X)};
    if k == 1 then return {structureSheaf(X),B};
    -- we build the exterior powers of B in a smart way
    -- we keep in memory the computations already done
    output := {structureSheaf(X),B}; 
    S = apply(S, s -> multipleExteriorPower(k,s)); -- I do all the heavy computations here
    for j from 2 to k do (
        C := compositions(length S,j);
        F := apply(C, c -> tensorProduct(for i from 0 to length S - 1 list (S#i)_(c#i)));
        output = output | {filtrationBundle(F,X)};
        );
    output
    )



------------------------ koszul --------------------------------------------------------------------


-- builds the Koszul complex of Y=(X,F) as a list of bundles {E_0=O_X,E_1=F',...,E_r=det(F')}
koszul (HomogeneousVariety,HomogeneousVectorBundle) := (X,F) -> (
    if F#?"koszul" then (
        return F#"koszul";
        )
    else (
        F' := dual F;
        D := determinant F';
        r := rank F;
        S := {D};
        S' := {structureSheaf X};
        -- for even r the middle term is wedge^(r/2) F' = wedge^(r/2) F (x) det F',
        -- one more step of the same recursion instead of a separate computation
        extTemp := multipleExteriorPower(floor(r/2),F);
        for i from 1 to floor((r-1)/2) do (
            S = S|{tensorProduct(extTemp#i,D)};
            S' = {dual extTemp#i}|S';
            );
        if even r then S = S|{tensorProduct(extTemp#(lift(r/2,ZZ)),D)}|S';
        if odd r then S = S|S';
        F#"koszul" = reverse S;
        return F#"koszul";
        );
    )


--------------------------- determinant ------------------------------------------------------------

determinantCoeff = method();
determinantCoeff(RootSystem,ZZ,Vector) := (R,k,v) -> (
    w := new MutableList from rank R:0;
    w#(k-1) = 1;
    w = weight(R,toList w);
    return scalarProduct(R,weight(R,entries v),w)/scalarProduct(R,w,w);
    );

-- for each marked node i of X: the root system of the component of the
-- parabolic nodes attached to i, the position of i in it, and the
-- (0-based) indices of that component. Depends only on X.
determinantData = X -> (
    if not X.cache#?"determinantData" then (
        R := X#"rootSystem";
        P0 := (X#"parabolicSubgroup")#"parabolic";
        X.cache#"determinantData" = for i in sort toList(set(1..rank(R))-P0) list (
            L := sort toList connectedComponent(R,P0,i);
            (i, subRootSystem(X,L), position(L, l -> l == i), L/(j -> j-1))
            );
        );
    X.cache#"determinantData"
    )

-- the slope c_1(E_t)/rank(E_t), on the marked nodes, is linear in the global
-- weight t (all weights of E_t differ from t by roots of the Levi part): row i
-- of this matrix is t -> determinantCoeff(R', pos+1, t^L) for the data (i,
-- R', pos, L) of the marked node i, as in determinant below. Depends only on X.
slopeMatrix = X -> (
    if not X.cache#?"slopeMatrix" then (
        n := rank X#"rootSystem";
        X.cache#"slopeMatrix" = matrix(QQ, for d in determinantData X list (
                (i, R', pos, L) := d;
                for j from 0 to n-1 list (
                    k := position(L, a -> a == j);
                    if k === null then 0
                    else determinantCoeff(R', pos+1, vector apply(#L, a -> if a == k then 1 else 0))
                    )
                ));
        );
    X.cache#"slopeMatrix"
    )

determinant HomogeneousVectorBundle := o -> E -> (
    X := E#"underlyingVariety";
    R := X#"rootSystem";
    P := X#"parabolicSubgroup";
    P0 := P#"parabolic";
    if E == homogeneousVectorBundle({},{},X) then return homogeneousVectorBundle({},{},X);
    if E#"irreducible" then (
        r := rank E;
        if r == 1 then return E;
        t := (E#"weights")#0;
        l := new MutableList from (rank R:0);
        for d in determinantData X do (
            (i, R', pos, L) := d;
            l#(i-1) = lift(determinantCoeff(R',pos+1, t^L)*r,ZZ);
            );
        l = weight(R,toList l);
        return homogeneousVectorBundle({l},{1},X);
        )
    else if #(E#"weights") == 1 then (
        t = (E#"weights")#0;
        r = rank homogeneousVectorBundle({t},{1},X);
        l = new MutableList from (rank R:0);
        for d in determinantData X do (
            (i, R', pos, L) := d;
            l#(i-1) = lift(determinantCoeff(R',pos+1, t^L)*r,ZZ);
            );
        l = weight(R,toList l);
        return homogeneousVectorBundle({((E#"multiplicities")#0)*l},{1},X);
        )
    else (
        M := {};
        for t in E#"weights" do (
            r = rank homogeneousVectorBundle({t},{1},X);
            l = new MutableList from (rank R:0);
            for d in determinantData X do (
                (i, R', pos, L) := d;
                l#(i-1) = lift(determinantCoeff(R',pos+1, t^L)*r,ZZ);
                );
            l = toList l;
            M = M | {l};
            );
        M = transpose matrix M;
        l = M * vector(E#"multiplicities");
        return homogeneousVectorBundle({l},{1},X);
        );
    )


determinant FiltrationBundle := o -> F -> (
    c := entries chern(1,F);
    X := F#"underlyingVariety";
    R := X#"rootSystem";
    P := X#"parabolicSubgroup";
    P = sort toList P#"parabolic";
    L := {};
    for i from 1 to rank R do (
        if not isMember(i,P) then (
            L = L | {c#0};
            c = drop(c,1);
            )
        else (
            L = L | {0};
            );
        );
    homogeneousVectorBundle({weight(R,L)},{1},X)
    )






-- internal helpers of WeylGroups (not exported there)
importFrom(WeylGroups, {"neighbors", "reindex", "smallSideDoubleEdge", "bigSideDoubleEdge",
        "branchPoint", "isEndPoint", "connectedDynkinType"})



-- given a root system with nodes marked by P, and given k not in P,
-- I want to find the parts of P that attach to k
connectedComponent = method();
connectedComponent (RootSystem,Parabolic,ZZ) := (R,P0,k) ->(
    f := P0 + set {k}; -- I also mark k
    D := dynkinDiagram R;
    P :=  sort toList P0;
    test := 0; -- if this value is 0 then it must repeat the loop because I have updated the connected component
    vertcompolist:=set {k}; -- will contain the sets of vertices of P that attach to k
    while test == 0 do (
        test = 1;
        for i in P do (
            if neighbors(D,i)*vertcompolist =!=set{} and not member(i,vertcompolist) then (
                vertcompolist = vertcompolist + set{i};
                test = 0;
                );
            );
        );
    return vertcompolist;
    );

    
-- Dynkin type with the components in the order of the nodes: unlike dynkinType
-- from WeylGroups, the components are not sorted (the numbering inside a
-- component may still be reversed)
orderedDynkinType = method()
orderedDynkinType DynkinDiagram := D -> new DynkinType from apply(connectedComponents D, connectedDynkinType)
orderedDynkinType RootSystem := R -> orderedDynkinType dynkinDiagram R


---------------------------------------------- dual of bundles -------------------------------------------------------------------------


-- -w0 as a permutation pi of the simple roots of R: w0(alpha_i) = -alpha_pi(i)
-- (an involution). The dual of the irreducible representation with highest
-- weight l has highest weight l' with l'_pi(i) = l_i, whatever the type of R
-- and however its nodes are numbered (a positional rule is
-- wrong as soon as the numbering of a component is not the standard one,
-- e.g. D4 minus node 1, where the A3 component is the chain 3-2-4).
oppositionPermutationCache = new MutableHashTable;
oppositionPermutation = R -> (
    key := rootSystemKey R;
    if not oppositionPermutationCache#?key then (
        w0 := longestWeylGroupElement R;
        n := rank R;
        oppositionPermutationCache#key = for i from 1 to n list (
            img := entries (w0 * simpleRoot(R,i));
            first select(1..n, j -> entries(-(simpleRoot(R,j))) == img)
            );
        );
    oppositionPermutationCache#key
    )

-- dual of a single weight component t (the representation's highest weight,
-- twisted by a line bundle) on X. This is the whole mathematical content of
-- "dual HomogeneousVectorBundle" below: it only depends on t and X, not on
-- the other weights/multiplicities of the bundle E it came from (for an
-- irreducible E, rank E == rank of this single irrep, so the old
-- three-way split into "irreducible" / "single weight" / "several weights"
-- was running the exact same computation three times with no real
-- difference -- here it's just applied once per weight).
--
-- The Levi part of the dual weight is obtained with the opposition
-- permutation -w_0 of the Levi root system (see oppositionPermutation),
-- which needs no case distinction on the Dynkin type or on the node labels.
dualWeight = (t,X) -> (
    R := X#"rootSystem";
    P := X#"parabolicSubgroup";
    P0 := P#"parabolic";
    Et := homogeneousVectorBundle({t},{1},X);
    r := rank Et;
    t1 := (toGlobalWeights(Et#"parabolicWeights",P))#0; -- component without line bundle
    c1 := chern(1,homogeneousVectorBundle({t1},{1},X));
    RL := leviRootSystem X;
    pi := oppositionPermutation RL;
    lt := entries (Et#"parabolicWeights")#0;
    dualLevi := new MutableList from lt;
    for i from 0 to #lt - 1 do dualLevi#(pi#i - 1) = lt#i;
    l := weight(RL, toList dualLevi);
    t2 := (toGlobalWeights({l},P))#0;
    c2 := chern(1,homogeneousVectorBundle({t2},{1},X));
    v := -(c1 + c2)/r;
    v = mixWeights((toParabolicWeights({t2},P))#0, (entries v)/(i -> lift(i,ZZ)), toList ((set toList(1..rank R)) - P0));
    t3 := t - t1; -- line bundle component
    weight(R, entries(vector v-t3))
    )

dual HomogeneousVectorBundle := E -> (
    E = E#1; -- I need this because in the definition of dual the options were written in a strange way...
    X := E#"underlyingVariety";
    R := X#"rootSystem";
    if X#"picardRank" == rank R then ( -- case of the complete flag
        return homogeneousVectorBundle(apply(E#"weights", t -> -t),E#"multiplicities",X);
        );
    homogeneousVectorBundle(apply(E#"weights", t -> dualWeight(t,X)), E#"multiplicities", X)
    )


dual FiltrationBundle := F -> (
    F = F#1; -- I need this because in the definition of dual the options were written in a strange way...
    X := F#"underlyingVariety";
    S := F#"factors";
    S = reverse S;
    S = apply(S, s -> dual s);
    filtrationBundle(S,X)
    )
    
