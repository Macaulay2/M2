newPackage(
	"AInfinity",
        Version => "1.0",
        Date => "November 29, 2026",
        Authors => {
            {Name => "David Eisenbud",
             Email => "de@math.berkeley.edu",
             HomePage => "https://eisenbud.github.io/"},
            {Name => "Mike Stillman",
             Email => "mes15@cornell.edu",
             HomePage => "https://mikestillman.github.io/"},
            {Name => "Janina Letz",
             Email => "jletz@math.uni-paderborn.de",
             HomePage => "https://math.uni-paderborn.de/ag/ag-letz/jletz"},
            {Name => "Frank Moore",
             Email => "moorewf@wfu.edu",
             HomePage => "https://users.wfu.edu/moorewf/"},
            {Name => "Keller VandeBogert",
             Email => "keller.v@uky.edu",
             HomePage => "https://sites.google.com/view/kellervandebogert/home"}
        },
	PackageExports => {"Complexes","DGAlgebras","PushForward","PrimaryDecomposition","LocalRings"},
        AuxiliaryFiles => true,
        Headline => "A-infinity structures, homotopy transfer, dual modules, and dualizing complexes",
	Keywords => {"Commutative Algebra"}
	)

export {
    "aInfinity",
    "burkeResolution",
    "golodBetti",
    "picture",
    "displayBlocks",
    "extractBlocks",
    "mapComponents",
    "mapComponents1",
    "adjacentBurkeComponents",
    "hasMinimalMult",
    "isGolodAInf",
    "isLocallyMinimal",
    "isLocallyAcyclic",
    "burkeDifferential",
    "golodRanks",
    "totalBetti",
    "oppositeAInfinityAlgebra",
    "dualAInfinityModule",
    "dualAInfinityStructure",
    "dualizingComplexViaAInfinity",
    "SAInfAlg", "AInfAlg", "SAInfMod", "AInfMod",
    "sAInfAlg", "aInfAlg", "sAInfMod", "aInfMod",
    "aInfOperation", "AInfOperations",
    "HomotopyEquivalence", "homotopyEquivalence", "minimizingEquivalence", "homotopyTransfer",
    "checkHomotopyEquivalence", "isNormalizedContraction", "SourceLimit", "TargetLimit",
    "sAInfAlgModel", "sAInfModModel", "checkStasheff", "burkeModule",
    "TensorOrder",
    --symbols
    "Bounded",
    "Check",
    "ShowRanks",
    "VerifyComplex"
    }

checkLengthLimit = value -> (
    if value =!= null and (not instance(value,ZZ) or value < 0) then
        error "LengthLimit must be null or a nonnegative integer";
    value
    )

checkOrder = value -> (
    if value =!= infinity and (not instance(value,ZZ) or value < 1) then
        error "Order must be infinity or a positive integer";
    value
    )
freeResolutionAfterPositiveRegrading = N -> (
    -- The A-infinity construction only uses homological degrees.  Compute the
    -- same ungraded resolution after assigning degree one to every ambient
    -- variable, then transport its matrices back.  This handles gradings with
    -- no positive heft and the inhomogeneous ZZ resolution path.  It is
    -- globally over the original polynomial ring.
    S := ring N;
    T := newRing(S, Degrees => toList(numgens S : 1), DegreeRank => 1);
    C := freeResolution coker substitute(presentation N,T);
    if length C == 0 then complex {substitute(C_0,S)}
    else complex apply(length C, i -> substitute(C.dd_(i+1),S))
    )

originMap = S -> map(coefficientRing S, S, toList(numgens S : 0))

checkNotLocalRing = R -> (
    if toString class R === "LocalRing" then
        error "rings constructed by localRing are not supported";
    S := try ring presentation R else null;
    if S =!= null and toString class S === "LocalRing" then
        error "rings constructed by localRing are not supported";
    R
    )

checkGlobalCoefficientSetup = R -> (
    checkNotLocalRing R;
    S := ring presentation R;
    kk := coefficientRing S;
    if not isField kk and kk =!= ZZ then
        error "global A-infinity computations currently require a coefficient field or ZZ";
    R
    )

-- Reduction modulo the variables is well defined on R = S/I only when
-- I is contained in the ideal of the variables.
vanishesAtOrigin = R -> isSubset(ideal presentation R,ideal vars ring presentation R)

checkVanishesAtOrigin = R -> (
    checkNotLocalRing R;
    if not vanishesAtOrigin R then
        error "this operation is interpreted at the origin; expected the defining ideal to be contained in the ideal of the variables";
    R
    )

checkOriginSetup = R -> (
    checkVanishesAtOrigin R;
    if not isField coefficientRing ring presentation R then
        error "expected the coefficient ring to be a field";
    R
    )

checkGolodSetup = R -> (
    checkOriginSetup R;
    S := ring presentation R;
    if not isSubset(ideal presentation R,(ideal vars S)^2) then
        error "Golod tests require a minimal presentation at the origin; expected the defining ideal to be contained in the square of the ideal of the variables";
    R
    )

ambientModule = M -> (
    R := ring M;
    S := ring presentation R;
    phi1 := substitute(presentation M, S);
    coker(phi1 | target phi1 ** presentation R)
    )

isLocallyMinimal = method()
isLocallyMinimal Complex := Boolean => C -> (
    S := checkVanishesAtOrigin ring C;
    red := originMap S;
    all(toList(min C + 1 .. max C), i -> red C.dd_i == 0)
    )

isLocallyAcyclic = method()
isLocallyAcyclic Complex := Boolean => C -> (
    checkVanishesAtOrigin ring C;
    if C.dd^2 != 0 then return false;
    lo := min C;
    hi := max C;
    if hi - lo <= 1 then return true;
    all(toList(lo+1..hi-1), i ->
        not isSubset(ann(HH_i C),ideal vars ring C))
    )

-- function to check whether the multiplication
-- 
minimalHigherProducts = (mR,n) -> (
   red := originMap(mR#"baseRing");
   mults := select(keys mR,k -> class k === List and #k >= 2 and #k <= n);
   all(mults,k -> red(mR#k) == 0)
   )

hasMinimalMultAtOrder = (R,n) -> (
   checkGolodSetup R;
   mR := aInfinity(R,Order=>n);
   if mR#?"SResolution" and not isLocallyMinimal mR#"SResolution" then
       error "the cached resolution of R is not minimal at the origin; minimality-dependent A-infinity tests would be meaningless";
   minimalHigherProducts(mR,n)
   )

hasMinimalMult = method()
hasMinimalMult Ideal := Boolean => I -> hasMinimalMult(quotient I, 2)
hasMinimalMult (Ideal, ZZ) := Boolean => (I,n) -> hasMinimalMult(quotient I, n)
hasMinimalMult (Ideal,InfiniteNumber) := Boolean => (I,n) -> hasMinimalMultAtOrder(quotient I,n)
hasMinimalMult Ring := Boolean => R -> hasMinimalMult(R,2)
hasMinimalMult (Ring,InfiniteNumber) := Boolean => (R,n) -> hasMinimalMultAtOrder(R,n)
hasMinimalMult (Ring,ZZ) := Boolean => (R,n) -> hasMinimalMultAtOrder(R,n)

-- Return the ambient ideal of a k-rational point of the quotient, whether
-- the caller describes it before or after passing to R.
rationalModelPoint = (R,p) -> (
    checkNotLocalRing R;
    I := ideal presentation R;
    S := ring I;
    if not instance(S,PolynomialRing) or not isField coefficientRing S then
        error "expected a quotient of a polynomial ring over a field";
    P := if ring p === S then p
         else if ring p === R then I + ideal lift(gens p,S)
         else error "expected a point ideal in the quotient or its ambient polynomial ring";
    if P == ideal(1_S) then error "expected a proper point ideal";
    if not isSubset(I,P) then error "the selected point is outside the quotient";
    -- When all variables reduce to constants, S/P is precisely k because
    -- P is proper. A positive-dimensional or non-rational ideal fails here.
    if any(gens S,x -> #(support(x % P)) != 0) then
        error "expected a closed point rational over the coefficient field";
    P
)

-- At a rational point the completed regular ambient ring is Q[[z_1,..,z_r]],
-- where z_1,..,z_r are independent linear parts, lifted to relations, and
-- Q is the minimal regular ambient ring. Because these parameters act as
-- zero on R, tensoring a minimal Q-resolution with their Koszul complex
-- gives P_R^S(t) = (1+t)^r P_R^Q(t).
intrinsicGolodByBetti = (R,mR,r) -> (
    A := mR#"SResolution";
    S := ring A;
    residue := originMap S;
    ranks := apply(length A+2,i -> rank mutableMatrix(residue A.dd_i));
    p := apply(length A+1,i -> rank A_i-ranks#i-ranks#(i+1));
    p = take(p,1+last positions(p,j -> j != 0));
    for j from 1 to r do (
        if #p < 2 then error "inconsistent ambient Betti polynomial";
        q := new MutableList from take(p,#p-1);
        for i from 1 to #q-1 do q#i = p#i-q#(i-1);
        if last p != last q or any(q,u -> u < 0) then
            error "inconsistent ambient Betti polynomial under elimination";
        p = toList q;
    );
    e := numgens S-r;
    -- Burke, Corollary 6.10: for M=k it suffices to compare through
    -- 1+max(pd_Q R, pd_Q k-1). Both projective dimensions are finite.
    bound := 1+max(#p-1,e-1);
    kR := coker vars R;
    mK := aInfinity(mR,kR);
    predicted := new MutableList from toList(bound+1:0);
    incomingRank := 0;
    for i from 0 to bound do (
        predicted#i = binomial(e,i) +
            sum(for j from 1 to min(#p-1,i-1) list p#j*predicted#(i-j-1));
        -- Build only through the next differential so a strict inequality
        -- in low degree terminates without constructing the rest of the bar.
        terms := burkeData(mR,mK,i+1);
        outgoing := burkeDifferentialFromData(mR,mK,terms,i+1);
        outgoingRank := rank mutableMatrix(residue outgoing);
        actual := rank terms#i-incomingRank-outgoingRank;
        if actual != predicted#i then return false;
        incomingRank = outgoingRank;
    );
    true
)

isGolodAInfAtOrigin = R -> (
    checkOriginSetup R;
    I := ideal presentation R;
    S := ring I;
    if isSubset(I,(ideal vars S)^2) then (
        mR := aInfinity R;
        if isLocallyMinimal mR#"SResolution" then return minimalHigherProducts(mR,infinity);
        return intrinsicGolodByBetti(R,mR,0);
    );

    -- Polynomial elimination of c*x+h (x absent from h, c an invertible
    -- scalar) preserves the origin since every relation vanishes there.
    J := try minimalPresentation I else null;
    if J =!= null then (
        T := ring J;
        if instance(T,PolynomialRing) and coefficientRing T === coefficientRing S
           and isSubset(J,(ideal vars T)^2) then return isGolodAInfAtOrigin(T/J);
    );

    residue := originMap S;
    linearRank := rank(residue jacobian I);
    -- The displayed generators bound the local number of generators from above.
    -- Independent linear parts remove that many parameters after completion.
    if numgens I-linearRank <= 1 then return true; -- regular or hypersurface
    intrinsicGolodByBetti(R,aInfinity R,linearRank)
)

isGolodAInfAtPoint = (R,p) -> (
    P := rationalModelPoint(R,p);
    S := ring P;
    coordinates := apply(gens S,x -> x % P);
    if all(coordinates,a -> a == 0) then return isGolodAInfAtOrigin R;
    -- f(x+a) defines the translate whose origin is the requested point a.
    translate := map(S,S,apply(gens S,coordinates,(x,a) -> x+a));
    isGolodAInfAtOrigin(S/(translate ideal presentation R))
)

isGolodAInf = method()
isGolodAInf Ideal := Boolean => I -> isGolodAInfAtOrigin quotient I
isGolodAInf Ring := Boolean => R -> isGolodAInfAtOrigin R
isGolodAInf(Ring,Ideal) := Boolean => (R,p) -> isGolodAInfAtPoint(R,p)
isGolodAInf(Ideal,Ideal) := Boolean => (I,p) -> isGolodAInfAtPoint(quotient I,p)

burkeResolution = method(Options=>{Check => false})

zeroOrSum = (targetModule,sourceModule,blocks) ->
    if #blocks == 0 then map(targetModule,sourceModule,0) else sum blocks

globalBurkeModuleResolution = (M,limit) -> (
    R := ring M;
    S := ring presentation R;
    RS := map(R,S);
    homogeneousInput := isHomogeneous R and isHomogeneous M;
    positiveRegrading := (homogeneousInput and heft S === null)
        or (not homogeneousInput and coefficientRing S === ZZ);
    Mres := if homogeneousInput and not positiveRegrading then
        freeResolution(pushForward(RS,M),LengthLimit=>limit)
    else (
        if not homogeneousInput then checkGlobalCoefficientSetup R;
        N := ambientModule M;
        if positiveRegrading then freeResolutionAfterPositiveRegrading N
        else freeResolution(N,LengthLimit=>limit)
        );
    (Mres,positiveRegrading))

burkeResolution(Module, ZZ) := Complex => o-> (M,len) ->(
    --put the map components together into a complex.
    if len < 0 then error "resolution length must be nonnegative";
    if not instance(o.Check,Boolean) then error "Check must be a Boolean";
    R := ring M;
    checkNotLocalRing R;
    if len == 0 then (
        (C0,regraded) := globalBurkeModuleResolution(M,0);
        V := R ** C0_0;
        return complex(if V == 0 then V else labeler({0},V)));
    mA := aInfinity R;
    mG := aInfinity(mA,M);
    data := burkeData(mA,mG,len);
    C := complex for t from 1 to len list burkeDifferentialFromData(mA,mG,data,t);
    F:=labeledTensorComplex(R,C);
    if o.Check == true then
        assert (0 == F.dd^2 and all(length F -1 , i-> 0 == HH_(i+1) F));
    F
    )

aInfinity = method(Options => {LengthLimit => null, Order => infinity, Check => true})
aInfinity Ideal := HashTable => o -> I -> aInfinity(quotient I,o)
aInfinity Ring := HashTable => o -> R -> (
    --R should be a factor ring of a polynomial ring S
    --An S-free resolution A of R^1 is added to the cache table of R,
    --along with tensor powers of the truncated shifted resolution
    --B = A_+[-1].
    --The HashTable returned contains the A-infinity structure on B
    --m: B^(**n) --> B through total degree LengthLimit, which defaults
    --to 1+max B; Order bounds the arity.
    --the maps m are given on each summand:
    --m#{u_1..u_p}: B_(u_1)**..**B_(u_p) -> B_(sum u-1)

checkNotLocalRing R;
m := new MutableHashTable;
m#"ring" = R;
checkLengthLimit o.LengthLimit;
checkOrder o.Order;
S := ring presentation R;
resolutionKey := "AInfinity.resolution";
tensorKey := "AInfinity.tensorPowers";
homogeneousRing := isHomogeneous R;
positiveRegrading := (homogeneousRing and heft S === null)
    or (not homogeneousRing and coefficientRing S === ZZ);
if not R.cache#?resolutionKey then (
    if not homogeneousRing then checkGlobalCoefficientSetup R;
    N := coker presentation R;
    R.cache#resolutionKey = if positiveRegrading
        then freeResolutionAfterPositiveRegrading N
        else freeResolution N;
    );
A := R.cache#resolutionKey;
if ring A =!= S then
    error "the cached AInfinity resolution has the wrong base ring";
if A.dd^2 != 0 then
    error "the cached AInfinity resolution is not a complex";

if length A == 0 then
    B := complex({labeler({2},S^0)},Base => 2)
else if length A == 1 then
    B = complex({labeler({2},A_1)},Base => 2)
else B = labeledTensorComplex complex(
        apply(length A-1, i -> 
	map(A_(i+1), A_(i+2), -A.dd_(i+2))), 
        Base => 2);
m#"resolution" = B;
m#"SResolution" = A;
m#"baseRing" = S;
m#"positiveRegrading" = positiveRegrading;

limit := 1+max B;
if o.LengthLimit =!= null then limit = min(limit,o.LengthLimit);
if o.Order === infinity then order := limit // 2 else order = min(o.Order, limit // 2);
-- Every operation m#k with sum k <= limit and #k <= order is recorded, and
-- no other higher operation is.  aInfinity(HashTable,Module) and the dual
-- constructions rely on this to detect truncated input.
m#"lengthLimit" = limit;
m#"order" = order;
m#"requestedOrder" = o.Order;

-- Publish the bound and its tensor powers together, only after construction
-- succeeds. An interrupt must leave either the previous complete entry or no
-- entry, never an advanced bound with missing/incomplete powers. Ignore the
-- old two-key cache, which may already have been left inconsistent by Ctrl+C.
tensorCache := if R.cache#?tensorKey then R.cache#tensorKey else null;
if tensorCache === null or tensorCache#0 < limit then (
    tensorCache = {limit, hashTable for t from 1 to limit//2 list
        t => labeledTensorComplex(toList(t:B), LengthLimit => limit)};
    R.cache#tensorKey = tensorCache;
    );
BB := tensorCache#1;

--m#{u_1}
apply(1+length B , i-> m#{i+2} = B.dd_(i+2));

--m#{u_1,u_2}
if order >= 2 then(
B2 := BB#2; -- labeledTensorComplex({B,B}, LengthLimit => limit);
A0 := complex {A_0};
d1 := map(A_0, B_2, A.dd_1); --the positive sign is a literal interpretation of Burke
d1d1 := hashTable for i from min B to max B2 -2 list 
       i+2 => (d1**id_(B_i))*(B2_(i+2))^[{2,i}] - (id_(B_i)**d1)*(B2_(i+2))^[{i,2}];

D := map(labeledTensorComplex{A0,B},B2,d1d1, Degree => -2);
assert (isComplexMap D);
m0 := nullHomotopy(D, FreeToExact => true);
for i from 4 to limit do(
    K := (componentsAndIndices B2_i)#1;
    for k in K do (
	k' := {k_0+k_1-1};
	m#k = map(target (B_(i-1))^[k'], source (B2_i)_[k],
	       (B_(i-1))^[k']*m0_i*(B2_i)_[k]
	        )
	)
    ));

--m#{u_1..u_t}
--note: limit == max B + 1; 
for t from 3 to order do(
    Bt := BB#t;
    con := concentration Bt;
    -- The cached tensor powers may extend beyond the present limit (they
    -- can come from an earlier call with a larger one); only degrees up to
    -- limit are constructed, so that the output does not depend on history.
    for i from con_0 to min(con_1,limit) do(
	K := (componentsAndIndices Bt_i)#1;
	for k in K do (
	    U := select(algebraMapComponents k, v -> #v_3>1);
    	    dm := - sum(
		for v in U list (
		k1 := k_{0..v_1-1};
		k2 := k_{v_1..v_2};
		k3 := k_{v_2+1..#k-1};
		fac1 := tensor(S,apply(k1, ell -> B_ell));
		fac3 := tensor(S,apply(k3, ell -> B_ell));
	        v_0 * m#(v_3)*(fac1 ** (m#k2) ** fac3)
		)
	    );
	    mk := dm//B.dd_(i-1);
	    if o.Check == true and B.dd_(i-1)*mk != dm then(
	        <<"i = "<<i<<" k = "<<k<<endl;
	        error"dm failed to lift in aInfinity(Ring)"
	        );
            m#k = map(B_(i-1), target Bt_i^[k], mk)
    )));
hashTable pairs  m
)

    
aInfinity(HashTable, Module) := HashTable => o -> (mR, M) -> (
    --R = ring M should be a factor ring of a polynomial ring S
    --mR = aInfinity R an A-infinity structure on a resolution A of R
    --M an R-module
    --The HashTable returned contains the A-infinity structure on 
    --an S-free resolution of M up to stage n.
    
m := new MutableHashTable;
m#"module" = M;
R := ring M;
checkNotLocalRing R;
if mR#?"ring" and mR#"ring" =!= R then
    error "the supplied A-infinity algebra belongs to a different quotient ring";
B := mR#"resolution";
S := ring presentation R;
if ring B =!= S then
    error "the supplied A-infinity algebra has the wrong polynomial base ring";
checkLengthLimit o.LengthLimit;
checkOrder o.Order;
A := if mR#?"SResolution" then mR#"SResolution" else freeResolution coker presentation R;

(Mres,positiveRegrading) := globalBurkeModuleResolution(M,infinity);
	
G := labeledTensorComplex{Mres};
m#"resolution" = G;
m#"SResolution" = Mres;
m#"baseRing" = S;
m#"positiveRegrading" = positiveRegrading;
limit := if o.LengthLimit =!= null then o.LengthLimit else 1+max G;
order := if length A == 0 then 1
    else if o.Order === infinity then 1 + limit // 2
    else min(o.Order,1 + limit // 2);
-- The module identities through total degree limit and arity order use the
-- algebra operations m#k with sum k <= limit and #k <= order-1.  Those with
-- sum k > 1+max B have zero target, so only the remaining ones are required.
-- A missing required operation would silently be treated as zero below.
if mR#?"lengthLimit" and mR#"lengthLimit" < min(limit,1+max B) then
    error "the supplied A-infinity algebra was constructed to too small a LengthLimit for this module structure";
if mR#?"order" and mR#"order" < min(order-1,(1+max B)//2) then
    error "the supplied A-infinity algebra was constructed to too small an Order for this module structure";
m#"lengthLimit" = limit;
m#"order" = order;
m#"requestedOrder" = o.Order;

--m#u, #u=1
  apply(length G , i-> m#{i+1} = G.dd_(i+1));    

BBG := hashTable for t from 1 to limit//2 list t => labeledTensorComplex(toList(t:B)|{G}, LengthLimit => limit);
m#"BBG" = BBG;
----m#u, #u=2
if order >= 2 and limit >= 2 then (
    BG := BBG#1; -- labeledTensorComplex({B,G}, LengthLimit => limit);
    A0 := complex {A_0};
    d1 := map(A_0, B_2, A.dd_1); -- the positive sign should in any case be the same as in aInfinity Ring.
    dG := hashTable for i from min G to min(limit-2, max G) list
                  i+2 => (d1**id_(G_i))*(BG_(i+2))^[{2,i}];
    D := map(A0**G, BG, dG, Degree => -2);
    (lo,hi) := concentration D;
    if o.Check == true and not all(toList(lo+1..hi), i ->
        (A0**G).dd_(i-2)*D_i == D_(i-1)*BG.dd_i)
    then error "the binary module homotopy is not a map of complexes";

    m0 := nullHomotopy(D, FreeToExact => true);
    for i from 2 to min(limit,1+(concentration G)_1) do(
        K := (componentsAndIndices BG_i)#1;
        for k in K do (
    	k' := {k_0+k_1-1};
    	m#k = map(G_(i-1), source (BG_i)_[k],m0_i*(BG_i)_[k])
    	)
        );
    );

--m#u, u = {u_1..u_t,u_(t+1)}, t>=2.

for t from 2 to order-1 do (
Bt := BBG#t; --labeledTensorComplex (toList(2:B)|{G}, LengthLimit => limit);
    con := concentration Bt;
    -- Bt can have terms of total degree above limit; those are not constructed.
    for i from con_0 to min(con_1,limit) do(
	K := (componentsAndIndices Bt_i)#1;
	for k in K do (
	    U := select(mapComponents k, v -> #v_3>1); -- the case #v3 = 1 would be d m#k
    	    mkTerms := for v in U list (
		k1 := k_{0..v_1-1};
		k2 := k_{v_1..v_2};
		k3 := k_{v_2+1..#k-2};
		k4 := last k; -- this would be k_(#k-1)
		fac1 := tensor(S,apply(k1, ell -> B_ell));
		fac3 := tensor(S,apply(k3, ell -> B_ell));
		fac4 := G_k4;
		if v_2 == #k-1 then (
		   mMap1 := if not m#?(v_3)
                       then map(
                           G_(sum v_3 - 1),
                           tensor(S,apply(drop(v_3,-1),ell -> B_ell)|{G_(last v_3)}),
                           0)
                       else m#(v_3)_[v_3];
                   mMap2 := if not m#?k2
                       then map(
                           G_(sum k2 - 1),
                           tensor(S,apply(drop(k2,-1),ell -> B_ell)|{G_(last k2)}),
                           0)
                       else m#(k2)_[k2];
		   v_0 * mMap1 * (fac1 ** mMap2)
		)
		else (
		   mRmap := if not mR#?k2
                       then map(B_(sum k2 - 1),tensor(S,apply(k2, ell -> B_ell)),0)
                       else mR#(k2)_[k2];
                   mMap := if not m#?(v_3)
                       then map(
                           G_(sum v_3 - 1),
                           tensor(S,apply(drop(v_3,-1),ell -> B_ell)|{G_(last v_3)}),
                           0)
                       else m#(v_3)_[v_3];
		   v_0 * mMap * (fac1 ** mRmap ** fac3 ** fac4)
	        )
	    );
	    dm := - sum mkTerms;
	    mk := dm//G.dd_(i-1);
	    if o.Check == true and G.dd_(i-1)*mk != dm then(
  	        <<"i = "<<i<<" k = "<<k<<endl;
	        error"dm failed to lift in aInfinity(Module)"
	        );
            m#k = map(G_(i-1), target Bt_i^[k], mk)
        )));
hashTable pairs  m)

aInfinity Module := HashTable => o -> M ->(
    mR := aInfinity(ring M, LengthLimit => o.LengthLimit, Order => o.Order, Check => o.Check);
    aInfinity(mR, M, o)
)


burkeData = method()
burkeData(HashTable,HashTable,ZZ) := List => (mA,mG,n) ->(
--F = burkeData(mA,mG,n) 
--produces the list of the free modules indexed 0..n in the Burke resolution,
--using the already-computed A-infinity algebra and module resolutions.
B := mA#"resolution";
G := mG#"resolution";
BB := {G}|apply(n//2, i->labeledTensorComplex(toList(i+1:B)|{G}, LengthLimit => n));
C := apply(n+1, i-> select(apply(BB,b-> b_i), c -> c != 0));
apply(C, c -> if #c == 0 then (ring B)^0 else burkeLabeledDirectSum c))

burkeData(Module,ZZ) := List => (M,n) ->(
--F = burkeData(M,n) 
--produces the list of the free modules indexed 0..n in the Burke resolution,
--in a form that things like F_5^[{3,2,0}] work (this is the projection).
--S = ring presentation ring M.
mA := aInfinity ring M;
mG := aInfinity(mA,M, LengthLimit => n);
burkeData(mA,mG,n))

mapComponents = method()
mapComponents List := List => u -> (
    --this serves for construction of the A-infinity structure on the resolution of a module 
    --AND for the construction of the differentials in the burke resolution. 
    --Only the last line differs from the program algebraMapComponents,
    --which has no distinguished last factor.
    
    --u = {u_0..u_n}; for i<n, u_i represents a free module in B, the truncated, shifted res of R^1; 
    --u_n represents a free module in G, the S-resolution of the R-module M.
    --output is a list whose elements have the form 
    --{sign, p,q,{v_0..v_m}} corresponding to
    --a map with
    --target =  {v_0..v_m} = {u_0..u_(p-1), v_p, u_(q+1)..u_n}
    --that collapses
    --u_p..u_q to a single index v_p = -1+sum(for i from p to q list u_i), 
    --where sign is (-1)^sum(apply p, i->u_i).
    --We require also v_0..v_(m-1)>=2 and v_m>=0; otherwise this is not 
    --the index of a module in the resolution.

    if #u == 0 or not all(u, i -> instance(i,ZZ)) then
        error "expected a nonempty list of integer Burke indices";
    if not all(drop(u,-1), i -> i >= 2) or last u < 0 then
        error "expected algebra indices at least 2 and a nonnegative final module index";

    sign := p-> (-1)^(sum apply(p, i->u_i)); 
    n := #u-1;
    L0 := apply(n+1, p-> {sign p, p,p,u_{0..p-1}|{u_p-1}|u_{p+1..n}});
    L1 := flatten apply(n, p -> for q from p+1 to n list {sign p, p,q,u_{0..p-1}|
	                         {-1+sum for i from p to q list u_i}|
		                 u_{q+1..n}});
    L := L0|L1;
    select(L, LL -> all (drop(LL_3,-1), p -> p >= 2) and last LL_3 >= 0)
    )

algebraMapComponents = method()
algebraMapComponents List := List => u -> (
    --this version is for the construction of the A-infinity algebra structure on a truncated,
    --shifted resolution of R = S/I. Only the last line differs from the program mapComponents,
    --which has a distinguished last factor with a different lower bound
    
    --u = {u_0..u_n}; u_i represents a free module in B, the truncated, shifted res of R^1; 
    --output is a list whose elements have the form 
    --{sign, p,q,{v_0..v_m}} corresponding to
    --a map with
    --target =  {v_0..v_m} = {u_0..u_(p-1), v_p, u_(q+1)..u_n}
    --that collapses
    --u_p..u_q to a single index v_p = -1+sum(for i from p to q list u_i), 
    --where sign is (-1)^sum(apply p, i->u_i).
    --We require also v_0..v_(m-1)>=2; otherwise this is not 
    --the index of a module to which we can apply m. 
    
    sign := p-> (-1)^(sum apply(p, i->u_i)); -- indices from 0 to p-1
    n := #u;
    L0 := apply(n, p-> {sign p, p, p, u_{0..p-1}|{u_p-1}|u_{p+1..n-1}});
    L1 := flatten apply(n, p -> for q from p+1 to n-1 list 
	      {sign p, p,q,
		  u_{0..p-1}|{-1+sum for i from p to q list u_i}|u_{q+1..n-1}});
    L := L0|L1;
    select(L, LL -> all (last LL, p -> p >= 2))
    )

burkeComponentOperation = (mA,mG,u,p,q) -> (
    B := mA#"resolution";
    S := ring B;
    G := mG#"resolution";
    n := #u - 1;
    left := tensor(S,for i from 0 to p-1 list B_(u_i));

    if q < n then (
        right := tensor(S,for i from q+1 to n-1 list B_(u_i));
        left ** mA#(u_{p..q}) ** right ** G_(u_n)
        )
    else left ** mG#(u_{p..q})
    )

burkeDifferentialListFromData = (mA,mG,F,t) -> (
    sourceLabels := (componentsAndIndices F_t)#1;
    targetLabels := (componentsAndIndices F_(t-1))#1;

    flatten for u in sourceLabels list (
        pieces := select(mapComponents u, v -> member(v#3,targetLabels));
        for v in pieces list (
            operation := burkeComponentOperation(mA,mG,u,v#1,v#2);
            v#0 * map(
                F_(t-1),
                F_t,
                (F_(t-1))_[v#3] * operation * (F_t)^[u]
                )
            )
        )
    )

burkeDifferentialFromData = (mA,mG,F,t) ->
    zeroOrSum(F_(t-1),F_t,burkeDifferentialListFromData(mA,mG,F,t))

burkeDifferentialList = method()
burkeDifferentialList (HashTable,HashTable, ZZ) := List => (mA,mG,t) -> (
    if t < 1 then error "Burke differential index must be positive";
    F := burkeData(mA,mG,t);
    burkeDifferentialListFromData(mA,mG,F,t)
)

burkeDifferential = method()
burkeDifferential (HashTable,HashTable, ZZ) := Matrix => (mA,mG,t) -> (
    if t < 1 then error "Burke differential index must be positive";
    burkeDifferentialFromData(mA,mG,burkeData(mA,mG,t),t)
    )

mapComponents(HashTable, HashTable, ZZ) := List =>(mA,mG,len) ->(
   --The output is a list D_1..D_len
   --where D_t is a list of  the matrices of maps 
   --F_t ->comp(u,F_t) -> comp(v, F_(t-1) -> F_(t-1)
   --where comp(u,F_t) is the component of F_t labeled u
   --and similarly for v,F_(t-1).
   --Thus sum D_t will be the map F.dd_t in the Burke resolution.
   if len < 0 then error "Burke differential length must be nonnegative";
   F := burkeData(mA,mG,len);
   for t from 1 to len list burkeDifferentialListFromData(mA,mG,F,t)
)

adjacentBurkeComponents = method()
adjacentBurkeComponents(HashTable, HashTable, ZZ) := List => (mA,mG,i) -> (
    if i < 0 then error "Betti index must be nonnegative";
    F := burkeData(mA,mG,i+1);
    incoming := if i == 0 then (
        -- The zeroth incoming differential is F_0 -> 0.
        {map((ring F_0)^0,F_0,0)}
        )
    else burkeDifferentialListFromData(mA,mG,F,i);
    outgoing := burkeDifferentialListFromData(mA,mG,F,i+1);
    {incoming,outgoing}
    )

-- Backward-compatible name from the upstream development version.
mapComponents1 = method()
mapComponents1(HashTable, HashTable, ZZ) := List => (mA,mG,i) ->
    adjacentBurkeComponents(mA,mG,i)

tensor(Ring, List) := {} >> o -> (R,L) -> (
    --note that A**B**C**..**D = (((A**B)**C)**..**D) = tensor(R,{A..D}).
    -- Retain the displayed factor order, which matters for chain complexes.
    if L === {} then return R^1;
    T := fold(L,(A,B) -> A ** B);
    if ring T === R then T else tensor(R,T)
    )


componentsAndIndices = (F) -> (
    if F == 0 then ({},{})
    else if not isDirectSum F then (
        -- F has no components
        ({F}, {null})
        )
    else if #components F == 1 then (
        if isLabeledDirectSum F then
            ({F}, indices F)
        else 
            ({F}, {null})
        )
    else (
        a := for i from 0 to #components F-1 list (
            (cs,ks) := componentsAndIndices((components F)#i);
            -- A plain labeled direct sum stores labels on the parent, while
            -- nested Burke summands can carry their own labels.
            if #cs == 1 and ks === {null} and isLabeledDirectSum F then
                (cs,{(indices F)#i})
            else (cs,ks)
            );
        (flatten(a/first), flatten(a/last))
        )
    )



golodRanks = method()
golodRanks (Module,ZZ) := List => (M,b) ->(
    --M is a module over a factor ring R = S/I, S a polynomial ring.
    --implements the rational function as power series. 
    --See Avramov, six lectures, p.50.
    --Output is the sequence of ranks, equal to those in the free resolution
    --if and only if M is a Golod module.
    if b < 0 then error "the bound must be nonnegative";
    R := ring M;
    checkGolodSetup R;
    p := presentation R;
    S := ring p;
    RS := map(R,S);
    homogeneousInput := isHomogeneous R and isHomogeneous M;
    (G,A) := if homogeneousInput and heft S =!= null then
        (freeResolution prune pushForward(RS,M), freeResolution coker p)
    else (
        -- Without a positive heft the resolutions need not be minimal.
        resolve := if homogeneousInput
            then freeResolutionAfterPositiveRegrading else freeResolution;
        (G0,A0) := (resolve ambientModule M, resolve coker p);
        if not isLocallyMinimal A0 or not isLocallyMinimal G0 then
            error "golodRanks requires S-free resolutions of R and M that are minimal at the origin";
        (G0,A0)
        );
    -- If h(t) = g(t)/(1-a(t)), compare coefficients in h=g+a*h.
    -- a_j = rank A_(j-1), j>=2. Compute only degrees 0..b,
    -- with integer coefficients and no auxiliary polynomial ring.
    gRanks := apply(1+length G,i -> rank G_i);
    aRanks := apply(length A,i -> rank A_(i+1));
    ranks := new MutableList from toList(b+1:0);
    for i from 0 to b do (
        ranks#i = if i < #gRanks then gRanks#i else 0;
        for j from 2 to min(i,#aRanks+1) do
            ranks#i = ranks#i + aRanks#(j-2)*ranks#(i-j);
        );
    toList ranks
    )

labeler = method()
--only direct sum modules can be labeled
labeler(Thing,Module) := (L,F) -> directSum(1:(L=>F));
--note that in labeling a direct sum, the labels must be applied to the modules
--And when the direct sum is formed.

label = method()
label(Module) := Thing => M-> (indices M)_0
label(List) := List => L-> apply(L, M ->(indices M)_0)

burkeLabeledDirectSum = method()
burkeLabeledDirectSum List := Module => L ->(
    --L is a list of labeled modules.
    ciL := apply(L, M -> componentsAndIndices M);
    directSum flatten apply(ciL, ci -> apply(#ci_0, i->(ci_1_i => ci_0_i)))
    )

-- A simultaneous construction of the tensor powers B^i and B^i ** G could
-- avoid recomputing common factors, but the present interface builds one
-- labeled tensor complex at a time.
labeledTensorComplex = method(Options => {LengthLimit => null})
labeledTensorComplex List := Complex => o -> L -> (
    --Input is L = {C_0..C_(p-1)}, a list of Complexes. 
    --Returns the tensor product D of the C_i. If LengthLimit => N is given, then
    --the result is computed only up to homological degree N.
    --Each term is labeled, so that the tensor product of {(C_i)_(u_i)} is labeled u = {..u_i..}
    --ComponentsAndIndices applied to D_i gives the correct list of indices, and
    --thus picture D works; but ALSO D_i_[u] and D_i^[u] return the inclusion
    --and projection correctly. (Note that this requires "double" labeling.)
    
    checkLengthLimit o.LengthLimit;
    if #L == 0 or not all(L,C -> class C === Complex) then
        error "expected a nonempty list of complexes";
    S := ring L_0;
    if #L == 1 then (
	B := L_0;
	top := if o.LengthLimit === null then max B else min(max B,o.LengthLimit);
	if top < min B then error "tensor complex has no terms in the requested range";
	F := for i from min B to top list labeler({i},B_i);
	if top == min B then
            return complex({first F},Base => min B);
	return complex(
            for i from min B to top - 1 list
                map(F_(i-min B),F_(i+1-min B),B.dd_(i+1)),
	    Base => min B)
        );
    p := #L;
    Min := apply(L, C->min C);
    Max := apply(L, C->max C);
    limit := if o.LengthLimit =!= null then min(o.LengthLimit,sum Max) else sum Max;
    -- Enumerate only degree tuples meeting the individual factor bounds.
    -- Varying the last index first preserves the order used by compositions.
    lower := apply(p,j -> sum(take(Min,j+1)));
    upper := apply(p,j -> sum(take(Max,j+1)));
    local degreeTuples;
    degreeTuples = (j,d) -> (
        if j == 0 then return {{d}};
        lo := max(Min_j,d-upper_(j-1));
        hi := min(Max_j,d-lower_(j-1));
        flatten for a from lo to hi list apply(degreeTuples(j-1,d-a),u -> append(u,a))
        );
    modules := apply(max(0,limit - sum Min + 1), i ->(
	    com := degreeTuples(p-1,i+sum Min);
	    apply(com, co -> 
		    (co => labeler(co, 
			       tensor(S,apply(p, pp->(L_pp)_(co_pp))))))
	));
--note the (necessary) double labeling.
    modules = select(modules, tt-> #tt != 0);

suitable := v-> if min v == 0 then position (v, vv -> vv == 1) else null;
     -- v is a list of ZZ. returns null unless v has the form
     -- {0...0,1,0..0}, in which case it returns the position of the 1.
    if #modules == 0 then error "tensor complex has no terms in the requested range";
    if #modules == 1 then return complex({map(S^0,directSum(1:(modules_0_0)),0)}, Base => sum Min -1);
    
    d := for i from 0 to #modules-2 list(	
        map(directSum modules#i,
            directSum modules#(i+1),
            matrix table( -- form a block matrix
                modules#i, -- rows of the table
                modules#(i+1), -- cols of the table
                (j,k) -> ( -- j,k each have the form (List => Module)
		    indtar := j#0;
		    indsrc := k#0;		    
                    tar := j#1;
                    src := k#1;
		    p := suitable(indsrc - indtar);
                    m := map(tar, src, 
			if p === null then 0 
			else(
			    sign := (-1)^(sum(indsrc_(toList(0..p-1))));
			    phi := sign*(
			    (tensor(S, apply(p, q -> L_q_(indtar_q))))
			    **
			    (L_p).dd_(indsrc_p)
			    **
                            tensor(S, apply(#L-p-1, q -> L_(p+q+1)_(indtar_(p+q+1)))))
			))
		    ))));
     (complex(d,Base => sum Min))
     )
	       
labeledTensorComplex Complex := Complex => o -> C -> labeledTensorComplex({C},o)

labeledTensorComplex(Ring, Complex) := Complex => o -> (R,C)->(
    --preserve the labels on C while tensoring each free module with R.
    --NOTE that C must be a labeled complex!
    
    c := for i from min C to max C list componentsAndIndices C_i;
    if #c_0_1 > 0 and first(c_0_1) === null then
        error "input complex must have a labeled first term";
    D := for j from 0 to max C - min C list
	if #c_j_0 == 0 then R^0
	else if #c_j_0 == 1 then
	    -- This avoids a directSum bug for one component.
	    labeler(c_j_1_0,R ** c_j_0_0)
	else directSum apply(#c_j_0,i -> labeler(c_j_1_i,R ** c_j_0_i));
    complex (for i from 1 to max C - min C list map(D_(i-1),D_i,R**C.dd_(i+min C)), Base => min C)
    )

isComplexMap = D -> (
    A := source D;
    B := target D;
    deg := degree D;
    isWellDefined D;
    (lo,hi) := concentration A;
    all(toList(lo+1..hi), i-> --make sure D is a map of complexes!
        (B.dd_(i+deg)*D_i  ==  D_(i-1)*A.dd_i)
	))

eagonSymbols = method()
eagonSymbols(ZZ,ZZ) := List => (n,i) ->(
    --symbol of the module Y^n_i, as a list of pairs, defined inductively from n-1,i+1 and n-1,0
    --assumes large number of vars and pd.
    if n === 0 then return {(i,{})};
    if i === 0 then return eagonSymbols(n-1,1);
    e' := eagonSymbols (n-1,0);
    e'1 := apply (e', L -> L_1|{i});
    eagonSymbols(n-1,i+1)|apply (#e', j-> (e'_j_0,e'1_j))
    )
golodBetti0 = (F,G,b) ->(
    --F,G finite free complexes (resolutions) over a ring S.
    --Compute the Betti table of what should be the Eagon resolution of 
    --the module resolved by G over the ring resolved by F
    --up to step b.
    symbs := apply(b+1, n -> eagonSymbols(n,0));
    mods := apply(symbs, s -> 
	directSum apply(#s, 
	    i -> G_(s_i_0) ** tensor(ring F,apply(s_i_1,j -> F_j))));
   if b == 0 then betti complex {mods_0}
   else betti complex apply(b,i->map(mods_i,mods_(i+1),0))
   )


golodBetti = method()
golodBetti (Module,ZZ) := BettiTally => (M,b) ->(
    --case where M is a module over a factor ring R = S/I,
    --MS is the same module over S
    --F = res I
    --K = res MS
    if b < 0 then error "the bound must be nonnegative";
    R := ring M;
    checkGolodSetup R;
    p := presentation R;
    S := ring p;
    phi1 := substitute(presentation M, S);
    phi := phi1 | target phi1 ** p;
    if isHomogeneous R and isHomogeneous phi and heft S =!= null then(
        MS := prune coker phi;
        K := res MS;
        F := res coker p)
    else (
        ranks := apply(golodRanks(M,b), r -> lift(r,ZZ));
        return if b == 0 then betti complex {S^(ranks_0)}
            else betti complex apply(b, i -> map(S^(ranks_i), S^(ranks_(i+1)), 0)));
    golodBetti0(F,K,b)
    )

totalBetti = method()
totalBetti(Module, ZZ) := ZZ => (M,i) ->(
    if i < 0 then error "Betti index must be nonnegative";
    R := ring M;
    checkOriginSetup R;
    if M == 0 then return 0;
    if i == 0 then (
        red := originMap R;
        return numgens prune(red ** M)
        );
    mA := aInfinity R;
    mG := aInfinity(mA,M);
    F := burkeData(mA,mG,i+1);
    differentials := for t from i to i+1 list burkeDifferentialFromData(mA,mG,F,t);
    residue := originMap(ring F_i);
    ranks := apply(differentials, d -> rank mutableMatrix(residue d));
    numgens(F_i) - sum ranks
    )


-- Tensor product B_{u1} ** ... ** B_{ut}; returns S^1 for the empty word.
tensorBWord = (B,u) -> tensor(ring B, apply(u, i -> B_i));

pairDegreeSum = (u,f) -> (
    if #u < 2 then 0 else sum for i from 0 to #u-2 list (
        sum for j from i+1 to #u-1 list f(u#i,u#j)
    )
);

reverseTensorSign = u -> (
    -- If the arity correction is c_r, reversal of an A-infinity
    -- composition forces c_r = c_s + c_(r-s+1).  The binary convention
    -- here has c_2 = 1, hence c_r = r-1 in every arity.
    pairDegreeSum(u,(a,b) -> a*b) + max(0,#u-1)
);

reverseTensorPermutation = (S,L) -> (
    src := tensor(S,L);
    tar := tensor(S,reverse L);
    if #L <= 1 then return map(tar,src,if numgens src == 0 then 0 else 1);

    firstFactor := first L;
    reversedRest := reverse drop(L,1);
    flip(firstFactor,tensor(S,reversedRest))
        * (firstFactor ** reverseTensorPermutation(S,drop(L,1)))
);

reverseTensorMap = (B,u) -> (
    (-1)^(reverseTensorSign u) * reverseTensorPermutation(ring B, apply(u, i -> B_i))
);

dualTensorSign = u -> (
    -- Additivity is forced by nested module operations.  With
    -- s(v)=v(v+1)/2+1, one also has
    -- reverseTensorSign(u)=sum s(u_i)+sum(u)+s(sum(u)-1) mod 2,
    -- so the dual module identities match the opposite algebra identities.
    if #u == 0 then 0
    else sum apply(u,v -> (v*(v+1))//2 + 1)
);

-- All nonempty words in {2,...,maxB} with total sum <= maxSum.
bWords = (maxB,maxSum) -> (
    if maxSum < 2 then {} else flatten for a from 2 to min(maxB,maxSum) list (
        {{a}} | apply(bWords(maxB,maxSum-a), w -> prepend(a,w))
    )
);

withinDualAInfinityLengthLimit = (key,limit) ->
    limit === null or sum(key) <= limit;

-- Partial dualization:
-- f : E ** H --> K
-- returns f^vee_last : E ** dual K --> dual H
--
-- This assumes the usual Macaulay2 tensor-basis ordering used by AInfinity:
-- columns of E ** H are grouped first by a basis vector of E, then by H.
partialDualLast = (f,E,H,K) -> (
    if f === 0 then map(dual H, E ** dual K, 0)
    else adjoint'(flip(dual H, K) * adjoint(f,E,H), dual K, dual H)
);

-- The dual of a left A-infinity module is naturally a left module over
-- the opposite A-infinity algebra in the suffix convention used by Burke.
--
-- LengthLimit follows the AInfinity convention: it bounds the total degree
-- sum(key) of higher operations.  Unary differentials are always retained.
oppositeAInfinityAlgebra = method(Options => {LengthLimit => null});
oppositeAInfinityAlgebra HashTable := opts -> mR -> (
    limit := checkLengthLimit opts.LengthLimit;
    B := mR#"resolution";
    -- Preserve the non-operation metadata, including the resolution, ring,
    -- and base ring.  The recorded limit is the smaller of the source limit
    -- and the requested one.
    pairs := apply(select(keys mR, key -> class key =!= List and key =!= "lengthLimit"),
        key -> key => mR#key);
    if mR#?"lengthLimit" then
        limit = if limit === null then mR#"lengthLimit" else min(limit,mR#"lengthLimit");
    if limit =!= null then pairs = append(pairs,"lengthLimit" => limit);

    for key in keys mR do if class key === List then (
        if #key == 1 then pairs = append(pairs, key => mR#key)
        else if withinDualAInfinityLengthLimit(key,limit) then (
            revkey := reverse key;
            if not mR#?revkey then
                error("oppositeAInfinityAlgebra: missing reversed operation " | toString revkey);
            rho := reverseTensorMap(B,key);
            f := mR#revkey;
            if source f != target rho then
                error "oppositeAInfinityAlgebra: source/target mismatch";
            if target f != B_(sum(key)-1) then
                error "oppositeAInfinityAlgebra: operation has the wrong target";
            pairs = append(pairs, key => f * rho);
        );
    );

    hashTable pairs
);

-- Given mA = A-infinity module structure on A, build the dual A-infinity
-- module structure on A^vee[p], where p = length A.  This is a module over
-- oppositeAInfinityAlgebra(mR), so B-words are reversed before dualizing.
--
-- This low-level helper constructs only the module operations.  The public
-- dualAInfinityStructure method below also packages the opposite algebra and
-- records the normalization shift.
--
-- LengthLimit bounds sum(key) for higher dual module operations.  It does not
-- truncate the underlying dual complex or its unary differential.
dualAInfinityModule = method(Options => {LengthLimit => null});
dualAInfinityModule(HashTable,HashTable) := opts -> (mR,mA) -> (
    limit := checkLengthLimit opts.LengthLimit;
    A := mA#"resolution";
    B := mR#"resolution";
    p := length A;
    maxB := max B;

    -- H_j = dual A_{p-j}, j = 0,...,p.
    -- Differential H_j --> H_{j-1} is dual(A_{p-j+1} --> A_{p-j}).
    -- Label H_j by {j}, as expected by AInfinity's Burke assembler.
    Hmodules := for j from 0 to p list directSum(1:({j} => dual A_(p-j)));
    dH := for j from 1 to p list
        map(Hmodules_(j-1), Hmodules_j, matrix dual(mA#{p-j+1}));
    H := if p == 0 then complex {first Hmodules} else complex dH;

    pairs := {
        "resolution" => H,
        -- AInfinity module structures carry the represented R-module under
        -- "module".  Retain it for compatibility and name its role explicitly.
        "module" => mA#"module",
        "sourceModule" => mA#"module"
    };
    -- The source "order" and "lengthLimit" describe the source operations,
    -- so they are not copied.
    for key in {"baseRing","positiveRegrading"} do
        if mA#?key then pairs = append(pairs,key => mA#key);
    if limit =!= null then pairs = append(pairs,"lengthLimit" => limit);

    -- Add the ordinary differentials.
    pairs = pairs | for j from 1 to p list {j} => dH#(j-1);

    -- Original structure map:
    --     mA#{u1,...,ut,i0} : B_u ** A_i0 --> A_i
    -- where i = sum(u)+i0-1.
    --
    -- Opposite dual structure map:
    --     mH#{u1,...,ut,j} : B_u ** dual A_i --> dual A_i0
    -- where j = p-i.
    for j from 0 to p do (
        for u in bWords(maxB, p-j+1) do (
            su := sum u;
            i := p - j;
            i0 := i - su + 1;
            if i0 >= 0 and i0 <= p
                and withinDualAInfinityLengthLimit(append(u,j),limit)
            then (
                revu := reverse u;
                keyA := append(revu,i0);
                Erev := tensorBWord(B,revu);
                expectedSource := Erev ** A_i0;
                f := if mA#?keyA then mA#keyA else (
                    -- A missing operation is harmless only when its source or
                    -- target is zero, in which case the typed zero is forced.
                    if numgens expectedSource != 0 and numgens A_i != 0 then
                        error("dualAInfinityModule: incomplete input; missing module operation " | toString keyA);
                    map(A_i,expectedSource,0)
                );
                if f =!= 0 and (
                    source f != expectedSource or target f != A_i
                ) then error(
                    "dualAInfinityModule: source/target mismatch for module operation "
                    | toString keyA
                );
                raw := partialDualLast(f,Erev,A_i0,A_i);
                -- The dual sign is additive under concatenation.  Use the
                -- unsigned permutation here: including reverseTensorMap's
                -- sign and then cancelling it obscures this formula.
                rho := reverseTensorPermutation(ring B,apply(u, v -> B_v));
                g0 := (-1)^(dualTensorSign u) * raw * (rho ** dual A_i);
                src := tensor(ring B,apply(u, v -> B_v) | {H_j});
                tar := H_(su+j-1);
                g := map(tar,src,matrix g0);
                pairs = append(pairs, append(u,j) => g);
            );
        );
    );

    hashTable pairs
);

checkAInfinityAlgebraForDual = (mR,limit) -> (
    checkLengthLimit limit;
    if not mR#?"resolution" then
        error "dualAInfinityStructure: the algebra structure has no resolution";
    if not mR#?"ring" then
        error "dualAInfinityStructure: the algebra structure has no ring";

    B := mR#"resolution";
    checkNotLocalRing ring B;
    if min B != 2 then
        error "dualAInfinityStructure: expected the shifted algebra resolution to start in degree 2";

    -- The complete finite structure has one operation for every word whose
    -- output can lie in B.  Requiring those keys prevents a truncated input
    -- from being silently interpreted as having zero higher operations.
    maxB := max B;
    for u in bWords(maxB,maxB+1) do (
        src := tensorBWord(B,u);
        tar := B_(sum(u)-1);
        if withinDualAInfinityLengthLimit(u,limit)
            and numgens src != 0 and numgens tar != 0 and not mR#?u
        then
            error("dualAInfinityStructure: incomplete input; missing algebra operation " | toString u);
    );

    mR
);

checkAInfinityModuleForDual = (mR,mA,limit) -> (
    checkAInfinityAlgebraForDual(mR,limit);
    if not mA#?"resolution" then
        error "dualAInfinityStructure: the module structure has no resolution";
    if not mA#?"module" then
        error "dualAInfinityStructure: the module structure has no represented module";

    A := mA#"resolution";
    B := mR#"resolution";
    if min A != 0 then
        error "dualAInfinityStructure: expected the module resolution to start in degree 0";
    if ring A =!= ring B then
        error "dualAInfinityStructure: algebra and module resolutions have different base rings";
    if ring(mA#"module") =!= mR#"ring" then
        error "dualAInfinityStructure: the represented module is not over the algebra's quotient ring";

    p := length A;
    if p >= 1 then for i from 1 to p do
        if numgens A_i != 0 and numgens A_(i-1) != 0 and not mA#?{i} then
            error("dualAInfinityStructure: incomplete input; missing module differential " | toString {i});

    mA
);

-- dualAInfinityStructure(mR,mA) returns the left A-infinity module structure
-- on A^vee[p] over the opposite algebra.  The returned hash table contains:
--   "algebra"            the opposite A-infinity algebra;
--   "resolution"         H_j = dual A_(p-j), indexed from 0 through p;
--   "normalizationShift" d-p, so H[-(d-p)] has normalized degrees d-i;
--   list keys             the dual A-infinity module operations.
--
-- The A-infinity indices deliberately remain nonnegative for compatibility
-- with AInfinity's Burke assembler.  normalizationShift records, but does
-- not apply, the later dualizing normalization.
--
-- Here LengthLimit has the AInfinity operation-degree meaning.  It is
-- unrelated to the normalized homological endpoint used by the option of the
-- same name on dualizingComplexViaAInfinity.
dualAInfinityStructure = method(Options => {LengthLimit => null});

dualAInfinityStructure(HashTable,HashTable) := opts -> (mR,mA) -> (
    limit := checkLengthLimit opts.LengthLimit;
    checkAInfinityModuleForDual(mR,mA,limit);
    mRop := oppositeAInfinityAlgebra(mR,LengthLimit=>limit);
    mDual0 := dualAInfinityModule(mR,mA,LengthLimit=>limit);
    -- The normalization uses the polynomial ring S, not ambient R: for a
    -- tower R = (S/I)/J, ambient R is S/I.
    pairs := apply(keys mDual0, key -> key => mDual0#key);
    pairs = pairs | {
        "algebra" => mRop,
        "ring" => mR#"ring",
        "normalizationShift" => dim ring mR#"resolution" - length mA#"resolution"
    };
    hashTable pairs
);

-- With one algebra input, construct and dualize its regular left module.
dualAInfinityStructure HashTable := opts -> mR -> (
    limit := checkLengthLimit opts.LengthLimit;
    -- Dual operations of small total degree can come from source-module
    -- operations near the top of its resolution.  Constructing the regular
    -- module therefore requires the complete finite source algebra even when
    -- the requested dual output is truncated.
    checkAInfinityAlgebraForDual(mR,null);
    R := mR#"ring";
    mA := aInfinity(mR,R^1);
    dualAInfinityStructure(mR,mA,LengthLimit=>limit)
);

-- With Bounded => true, the output is the bounded truncation
-- tau_{<=p} Burke(A^vee[p]), p = pdim_S R, shifted to normalized degrees;
-- its top term is generally a nonfree cokernel.
-- With Bounded => false, LengthLimit => n returns the free Burke model
-- through normalized homological degree n.
-- This is the ungraded normalization RHom_S(R,S)[dim S]; no internal
-- canonical-module twist is added for a graded presentation.
--
-- A finite free prefix generally has spurious homology in its terminal degree:
-- it records the dualizing model only through the requested prefix and is not,
-- by itself, a bounded dualizing complex.
dualizingComplexViaAInfinity = method(Options => {
    Bounded => true,
    LengthLimit => null,
    Check => true,
    VerifyComplex => true
});

checkDualizingOptions = opts -> (
    if opts.Bounded =!= true and opts.Bounded =!= false then
        error "Bounded must be a Boolean";
    if opts.LengthLimit =!= null
        and (not instance(opts.LengthLimit,ZZ) or opts.LengthLimit < 0)
    then error "LengthLimit must be null or a nonnegative homological degree";
    if opts.Bounded and opts.LengthLimit =!= null then
        error "LengthLimit is only available with Bounded => false";
    if not opts.Bounded and opts.LengthLimit === null then
        error "Bounded => false requires LengthLimit => n";
    if opts.Check =!= true and opts.Check =!= false then
        error "Check must be a Boolean";
    if opts.VerifyComplex =!= true and opts.VerifyComplex =!= false then
        error "VerifyComplex must be a Boolean";
);

checkDualizingAmbient = S -> (
    -- Broader coefficient rings are deferred until Macaulay2 supplies the
    -- needed resolution machinery.  They would also require a known
    -- normalized dualizing complex for the coefficient ring; S[dim S] is
    -- not valid for an arbitrary base.
    kk := coefficientRing S;
    if not isField kk and kk =!= ZZ then
        error "dualizingComplexViaAInfinity currently requires a polynomial ambient ring over a field or over ZZ";
    S
);

dualizingComplexViaAInfinity PolynomialRing := opts -> S -> (
    checkDualizingOptions opts;
    checkDualizingAmbient S;
    if not opts.Bounded and opts.LengthLimit < dim S then
        error("LengthLimit must be at least the first normalized homological degree " | toString dim S);
    (complex {S^1})[-dim S]
);

dualizingComplexViaAInfinity Ideal := opts -> I ->
    dualizingComplexViaAInfinity(quotient I,opts);

dualizingComplexViaAInfinity QuotientRing := opts -> R -> (
    checkDualizingOptions opts;
    S := checkDualizingAmbient ring presentation R;
    d := dim S;
    if 1_R == 0_R then return (complex {R^0})[-d];

    -- A-infinity algebra structure on A_+[1].
    mR := aInfinity(R, Check => opts.Check);

    -- A-infinity module structure on the S-free resolution A of R.
    -- Here R^1, viewed as an R-module, pushes forward to R as an S-module.
    mA := aInfinity(mR, R^1, Check => opts.Check);

    A := mA#"resolution";
    p := length A;

    -- Construct the packaged dual A-infinity structure.
    mH := dualAInfinityStructure(mR,mA);
    mRop := mH#"algebra";
    lo := mH#"normalizationShift";
    if not opts.Bounded and opts.LengthLimit < lo then
        error("LengthLimit must be at least the first normalized homological degree " | toString lo);

    -- In bounded mode, degree p+1 supplies the map used to form the top
    -- cokernel.  In free mode, LengthLimit is a normalized output degree, so
    -- subtract the normalization shift to obtain the Burke degree.
    -- The A-infinity data above are already complete for arbitrary prefixes:
    -- operations with larger total degree have zero target in the finite
    -- complexes B and H.
    burkeTopDegree := if opts.Bounded then p+1 else opts.LengthLimit-lo;
    F := burkeData(mRop,mH,burkeTopDegree);
    diffs := for t from 1 to burkeTopDegree list (
        dS := burkeDifferentialFromData(mRop,mH,F,t);
        map(R ** target dS, R ** source dS, substitute(matrix dS,R))
        );

    if opts.VerifyComplex and burkeTopDegree >= 2 then (
        for n from 1 to burkeTopDegree-1 do (
            if diffs#(n-1) * diffs#n != 0 then
                error("the Burke maps do not square to zero on normalized homological degree " | toString(n+1+lo));
        );
    );

    if not opts.Bounded then (
        if burkeTopDegree == 0 then
            return (complex {R ** (mH#"resolution")_0})[-lo];
        return (complex diffs)[-lo];
    );

    -- Since A^vee[p] has no homology above degree p, Burke(A^vee[p])
    -- is acyclic above p.  Replace the tail C_{p+1}->C_p by its cokernel.
    dtop := diffs#p;       -- C_{p+1} --> C_p
    if p == 0 then return (complex {coker dtop})[-lo];

    dp := diffs#(p-1);     -- C_p --> C_{p-1}
    top := coker dtop;

    -- The map C_p -> C_{p-1} descends to coker(dtop).
    dpbar := map(target dp, top, dp);

    boundedDiffs := (for n from 1 to p-1 list diffs#(n-1)) | {dpbar};

    (complex boundedDiffs)[-lo]
);
load "./AInfinity/structures.m2"
load "./AInfinity/scalars.m2"
load "./AInfinity/module-tensor.m2"
load "./AInfinity/dg-pieces.m2"
load "./AInfinity/dg-conversion.m2"
load "./AInfinity/dg-module-conversion.m2"
load "./AInfinity/operation-input.m2"
load "./AInfinity/operation-evaluation.m2"
load "./AInfinity/equivalence.m2"
load "./AInfinity/equivalence-checks.m2"
load "./AInfinity/equivalence-minimize.m2"
load "./AInfinity/contract.m2"
load "./AInfinity/transfer-trees.m2"
load "./AInfinity/module-transfer.m2"
load "./AInfinity/joint-source.m2"
load "./AInfinity/transfer.m2"
load "./AInfinity/models.m2"
load "./AInfinity/typed-burke.m2"
load "./AInfinity/blocks.m2"
load "./AInfinity/point-golod.m2"
load "./AInfinity/point-burke.m2"
load "./AInfinity/table-conversions.m2"

beginDocumentation()
load "./AInfinity/typed-docs.m2"
load "./AInfinity/dg-docs.m2"
load "./AInfinity/scalar-docs.m2"
load "./AInfinity/module-docs.m2"
load "./AInfinity/operation-docs.m2"
load "./AInfinity/equivalence-docs.m2"
load "./AInfinity/transfer-docs.m2"
load "./AInfinity/joint-docs.m2"
load "./AInfinity/contract-docs.m2"
load "./AInfinity/merged-docs.m2"

doc ///
Key
  AInfinity
Headline
  A-infinity structures, homotopy transfer, dual modules, and dualizing complexes
Description
  Text
   An $A_\infty$-algebra is a graded module with multilinear operations
   $m_n$ of homological degree $n-2$ satisfying the Stasheff identities.
   Write $d=m_1$ and $ab=m_2(a,b)$. The first identity gives $d^2=0$.
   The second is the graded Leibniz rule $d(ab)=d(a)b+(-1)^{|a|}a\,d(b)$
   for homogeneous $a$. The third says that $m_3$ is a chain homotopy
   between the two ways of multiplying three elements, $(ab)c$ and $a(bc)$.
   The higher identities express the compatibilities among these homotopies.
  Text
   Let $S$ be a polynomial ring and $R=S/I$. Any minimal $S$-free
   resolution $A$ of $R$ admits an $A_\infty$-algebra structure lifting
   multiplication on $R$. If $M$ is an $R$-module, an $S$-free resolution
   $G$ of $M$ likewise admits a compatible $A_\infty$-module structure over $A$
   lifting the action of $R$ on $M$.
  Text
   Avramov's example lets us see a nonzero $m_3$ on a minimal resolution.
   Take $M$ to be the residue field.
   Converting the models to @TO AInfAlg@ and @TO AInfMod@ puts them in the
   homological grading of the original resolutions.
  Example
   S = QQ[x,y,z,w]
   R = S/ideal(x^2,x*y,y*z,z*w,w^2)
   B = sAInfAlgModel R;
   H = sAInfModModel(B,coker vars R);
   A = aInfAlg B;
   G = aInfMod H;
   (class A, class G)
   complex A
   complex G
  Text
   The type @TO AInfAlg@ records the higher products on the resolution
   of $R$, and @TO AInfMod@ records their action on the
   resolution of the residue field. The first complex has ranks
   $1,5,7,4,1$. The second is the Koszul complex on $x,y,z,w$ with
   ranks $1,4,6,4,1$. Use @TT "(complex A)_i"@ for the
   degree-$i$ free module. Here $A_1=S(-2)^5$, with one generator of
   internal degree two for each of the five quadratic equations defining $R$.
   On this module, @TT "E_j"@ selects basis vector $e_j$, counting from zero.
   The @TO (symbol **, Vector, Vector)@ operator forms a tensor product, so
   @TT "E_0 ** E_2 ** E_4"@ gives the vector $e_0\otimes e_2\otimes e_4$.
  Example
   i = 1;
   E = (complex A)_i
   m3 = A#"mm"#{1,1,1};
   v = E_0 ** E_2 ** E_4;
   m3 * v
  Text
   The key @TT "{1,1,1}"@ selects the matrix of $m_3:A_1^{\otimes 3}\to A_4$.
   The single @TT "*"@ in @TT "m3 * v"@ applies that matrix to the tensor.
   The $5^3=125$ columns correspond to ordered triples of basis vectors
   of $A_1$. The selected column has entry $1$, so $m_3(e_0,e_2,e_4)$
   is the chosen generator of the rank-one module $A_4$. To evaluate
   this product directly on the basis vectors and take its boundary,
   use @TO (aInfOperation,AInfAlg)@.
  Example
   m = aInfOperation A;
   t = m_3(E_0,E_2,E_4)
   m_1(t)
  Text
   The first column is the same generator of $A_4$. Its boundary
   $(-w,-z,-y,x)^{\mathsf T}$ in $A_3$ measures the failure of
   associativity on this triple. The example on the @TO AInfAlg@ page
   computes the two parenthesizations and compares their difference
   with this vector. To compute the higher products on
   $\operatorname{Tor}^S_*(R,\mathbb Q)$, see the residue-field example
   in @TO (baseChange,AInfAlg,RingMap)@.
  Text
   The relative bar construction forms a complex with underlying graded module
   $R\otimes_S\operatorname{Bar}(A)\otimes_S G$. Here $\operatorname{Bar}(A)$
   consists of tensors of elements of positive homological degree in $A$,
   with each factor shifted up one degree. The empty tensor contributes a
   copy of $S$. The differential applies the higher products to consecutive
   algebra inputs and the module operations to the final inputs. Jesse Burke showed that this
   complex is an $R$-free resolution of $M$. In this package, we call it the Burke resolution.
  Text
   To inspect one term of the Burke resolution, use @TO burkeModule@ with
   the shifted models $B$ and $H$. Here $V$ is its term in homological degree two.
  Example
   V = burkeModule(R,B,H,2)
   indices V
   apply(indices V, u -> rank source V_[u])
  Text
   @TT "indices V"@ lists the labels of the direct summands of $V$ in order.
   In each label the last entry is a homological degree in $H$, and each
   preceding entry is the degree of a tensor factor from $B$. The entries
   add up to the homological degree of the term.
   Thus @TT "{2}"@ means $R\otimes_S H_2$, and @TT "{2,0}"@ means
   $R\otimes_S B_2\otimes_S H_0$. These exhaust degree two because every
   algebra factor has degree at least two and $H$ starts in degree zero.
  Text
   The ranks @TT "{6, 5}"@ explain the eleven generators in the output for $V$.
   The first summand comes from the Koszul resolution of the residue field
   over $S$. Its degree-two basis has one element for each of the
   $\binom{4}{2}=6$ pairs of variables. In the second summand $H_0=S$, so
   its five basis vectors come from $B_2=A_1$, one for each defining quadric.
   Together the two summands give
   $V\cong R(-2)^6\oplus R(-2)^5$. The printed @TT "degrees {11:2}"@ records
   the internal polynomial degree of those eleven generators.
  Text
   @TT "V_[{2,0}]"@ is the inclusion of the five-generator summand.
   Its composite with $d_2$ displays those five columns of the differential.
   To select basis vector $j$ within the summand, use @TT "inc * (source inc)_j"@.
  Example
   inc = V_[{2,0}];
   source inc
   d2 = burkeDifferential(R,B,H,2);
   d2 * inc
   d2 * (inc * (source inc)_0)
  Text
   Here $d_1$ is the row $(x,y,z,w)$. The first column $(x,0,0,0)^t$ of the
   block therefore represents the relation $x^2=0$ in $R$. Reading the
   entries as polynomials in $S$, the row times the full block gives
   $(x^2,xy,yz,zw,w^2)$. These are precisely the defining equations of $R$,
   so all five columns lie in $\ker d_1$ over $R$.
  Text
   Use @TO burkeResolution@ to compute it through a given homological degree.
   In the next example the residue field of a Golod ring has a minimal Burke
   resolution. Compare it with the minimal resolution computed by @TO res@.
  Example
   S = ZZ/101[a,b,c]
   R = S/(ideal(a)*ideal(a,b,c))
   M = coker vars R
   F = burkeResolution(M,8);
   apply(0..3,i -> rank F_i)
   betti F == betti res(M,LengthLimit=>8)
  Text
   The first ranks are $1,3,6,13$. In degree two, the six generators account
   for the three Koszul relations on $a,b,c$ and the three equations
   $a^2,ab,ac$ defining $R$. The result @TT "true"@ says that in each degree
   through eight the Burke resolution has exactly the internal shifts of the
   minimal resolution.
  Text
   To inspect the higher products, call @TO aInfinity@ once for $R$ and use
   that algebra table when computing the module table. The matrix stored
   under the key @TT "{2,2}"@ is the binary product on two inputs of shifted
   homological degree two. Convert the complete tables to typed objects
   with @TO (sAInfAlg,HashTable)@ to check the Stasheff identities.
  Example
   mR = aInfinity R;
   mM = aInfinity(mR,M);
   mR#{2,2}
   E = (mR#"resolution")_2;
   mR#{2,2} * (E_0 ** E_1)
   B = sAInfAlg mR;
   G = sAInfMod(mR,mM);
   (checkStasheff B, checkStasheff G)
  Text
   The nine columns correspond to ordered pairs of the generators for
   $a^2,ab,ac$. The selected product has coordinates
   $(-a,0,0)^{\mathsf T}$ in $B_3$. Thus the product of the first two
   generators is $-a$ times the first syzygy generator. Every entry of
   the matrix vanishes modulo $(a,b,c)$, so all these binary products
   vanish after passing to the residue field.
   The two truth values verify the Stasheff identities first for the algebra
   and then for its action on the module.
  Text
   To test Golodness at the homogeneous maximal ideal $(a,b,c)$ of this
   same ring, use @TO isGolodAInf@.
  Example
   isGolodAInf R
  Text
   The result @TT "true"@ means that the Betti numbers of the residue field
   attain the Golod bound in every degree. The earlier comparison displayed
   the agreement through degree eight.
  Text
   A different way to obtain higher operations is to start with a DG algebra
   and cancel a contractible pair in its underlying complex. To multiply
   two elements of the smaller complex, lift them to the DG algebra,
   multiply there, and project back. The contracting homotopy can produce
   a nonzero ternary product. Use @TO homotopyTransfer@ to compute these
   operations. Given equivalences for both the algebra and a module,
   @TO (homotopyTransfer,HomotopyEquivalence,HomotopyEquivalence)@ also
   gives the higher actions over the smaller algebra.
  Text
   For duality, use @TO dualAInfinityStructure@
   for a module over the opposite algebra, or @TO dualizingComplexViaAInfinity@
   for a normalized dualizing complex of $R$.
Contributors
  @HREF{"https://kschwede.github.io/", "Karl Schwede"}@ <@HREF{"mailto:schwede\@math.utah.edu", "schwede\@math.utah.edu"}@>
SeeAlso
 burkeResolution
 (burkeResolution,Module,ZZ,Ideal)
 aInfinity
 (aInfAlg,DGAlgebra)
 HomotopyEquivalence
 minimizingEquivalence
 (contract,AInfAlg,ZZ,ZZ,ZZ)
 homotopyTransfer
 (homotopyTransfer,HomotopyEquivalence,HomotopyEquivalence)
 sAInfAlgModel
 checkStasheff
 isGolodAInf
 oppositeAInfinityAlgebra
 dualAInfinityStructure
 dualizingComplexViaAInfinity
References
 Luchezar L. Avramov, @HREF{"https://people.math.sc.edu/kustin/teaching/746/Avramov-Infinite-Free-Resolutions.pdf#page=22", "Infinite Free Resolutions"}@, Theorem 2.3.1.
 Jesse Burke, @HREF{"https://arxiv.org/abs/1508.03782", "Higher Homotopies and Golod Rings"}@, Proposition 3.6, Example 3.11, and Theorem 3.13.
///

doc///
Key
 aInfinity
 (aInfinity, Ideal)
 (aInfinity, Ring)
 (aInfinity, Module)
 (aInfinity, HashTable, Module)
 [aInfinity, LengthLimit]
 [aInfinity, Check]
 [aInfinity, Order]
Headline
 compute higher products and module actions on free resolutions
Usage
 mR = aInfinity R
 mR = aInfinity I
 mX = aInfinity(mR, X)
 mX = aInfinity X
Inputs
 R:Ring
  of the form $R=S/I$, where $S$ is a polynomial ring
 I:Ideal
  an ideal in a polynomial ring, interpreted as @TT "aInfinity(quotient I)"@
 mR:HashTable
  output of @TT "aInfinity R"@
 X:Module
  an $R$-module whose ambient free resolution receives the module structure
 LengthLimit => ZZ
  Bound the sum of the shifted input degrees of higher operations
 Check => Boolean
  Verifies that the lifts in the construction were successful
 Order => ZZ
  A positive integer or @TT "infinity"@ (the default). Bounds the number of inputs to each operation, including the module input for a module operation.
Outputs
 mR:HashTable
  an $A_\infty$-algebra structure on an $S$-free resolution of $R$
 mX:HashTable
  an $A_\infty$-module structure on an $S$-free resolution of $X$ over the algebra encoded by @TT "mR"@
Description
 Text
   Multiplication on $R=S/I$ lifts to a binary product on an $S$-free
   resolution $A$ of $R$. Its associativity holds up to a homotopy $m_3$,
   and the higher products give the compatibilities among these homotopies.
   For an $R$-module $X$, the action of $R$ on $X$ lifts in the same way
   to an action on an $S$-free resolution of $X$.
 Text
   What is the product of the generators corresponding to $a^2$ and $ab$
   in the running example? The table uses the shifted degrees $B_i=A_{i-1}$
   for $i\ge 2$, so these generators belong to $E=B_2$. The lookup
   @TT "mR#{2,2}"@ gives the map $B_2\otimes_S B_2\to B_3$.
 Example
   S = ZZ/101[a,b,c];
   R = S/(ideal(a)*ideal(a,b,c));
   mR = aInfinity R;
   B = mR#"resolution";
   E = B_2;
   mR#{2,2} * (E_0 ** E_1)
   (B.dd_3)_{0}
 Text
   The first column gives $m_2(e_0,e_1)=-a f_0$, where $f_0$ is the first
   basis vector of $B_3$. The second gives $d(f_0)=b e_0-a e_1$.
   This is the syzygy $b(a^2)-a(ab)=0$. The product singles out the
   relation between the two equations that were multiplied.
 Text
   A module operation can also explain why a Burke resolution has excess
   generators. In the following presentation of $X$ the two columns give
   the relations $a e_0+b e_1=0$ and $b e_0+c e_1=0$.
 Example
   X = coker map(R^2,R^{2:-1},matrix{{a,b},{b,c}})
   mX = aInfinity(mR,X);
   rank sub(mX#{2,0},S/ideal vars S)
   F = burkeResolution(X,2);
   (rank F_1,rank (res(X,LengthLimit=>2))_1)
 Text
   The module action $B_2\otimes_S G_0\to G_1$ has rank four over the
   residue field. This block of the second Burke differential therefore
   cancels four degree-one generators. The Burke term has six generators
   and the minimal resolution has two, exactly the two displayed relations.
 Text
   In general, a list key $u=(i_1,\ldots,i_t)$ selects a map of degree $-1$
   from $B_{i_1}\otimes_S\cdots\otimes_S B_{i_t}$ to $B_{i_1+\cdots+i_t-1}$.
   In a module table the last input belongs to $G$, the resolution of $X$.
   The differential on $B$ is the negative of the corresponding differential
   on $A$. A singleton key records a differential.
 Example
   short = aInfinity(R,LengthLimit=>3);
   short#{4}
   (short#?{4}, short#?{2,2})
 Text
   The column $(-c,b,-a)^{\mathsf T}$ is the differential of the
   generator in shifted degree four. Its key is present because
   the entire unary differential is retained. The binary
   product needs total input degree four, which exceeds the bound three.
   @TT "Order"@ instead bounds the number of inputs, including the last
   module input. The call @TT "aInfinity X"@ computes both the algebra
   table and the action with the same options.
 Text
   The same construction works with positive weights. Here the three
   variables have weights $1,2,3$, and all Burke differentials preserve
   internal degree.
 Example
   S = ZZ/101[a,b,c, Degrees=>{1,2,3}];
   R = S/(ideal(a^2)*ideal(a,b,c));
   F = burkeResolution(coker vars R,4);
   F.dd_1
   degrees F_1
   isHomogeneous F
 Text
   The three entries of $d_1=(a,b,c)$ have weights $1,2,3$.
   The corresponding source shifts give $F_1=R(-1)\oplus R(-2)\oplus R(-3)$,
   so this map has internal degree zero.
 Text
   If a homogeneous presentation has no positive heft, the method temporarily
   assigns the variables degree one, computes the ambient free resolution,
   and transports its matrices back to the original ring. Here $a$ originally
   has degree zero. The two entries verify that temporary regrading was used
   and that the transported differentials compose to zero.
 Example
   S = QQ[a,b, Degrees=>{0,1}];
   R = S/((a^2-a)*ideal(a,b));
   mR = aInfinity R;
   F = burkeResolution(R^1,3,Check=>true);
   (mR#"SResolution").dd_1
   (mR#"positiveRegrading", F.dd^2 == 0)
 Text
   The transported differential has entries $a^3-a^2$ and $a^2b-ab$.
   In the original grading these have degrees zero and one, respectively.
   They generate the defining ideal $(a^2-a)(a,b)$.
SeeAlso
 burkeResolution
 oppositeAInfinityAlgebra
 dualAInfinityStructure
References
 Jesse Burke, Higher Homotopies and Golod Rings. arXiv:1508.03782v2, October 2015.
Caveat
  @TO aInfinity@ computes globally over the polynomial ambient ring. A Burke
  resolution at a rational point can be requested with @TT "burkeResolution(M,n,p)"@.
  Rings produced by @TT "localRing"@ are not supported.
  Inhomogeneous input currently requires a coefficient field or @TT "ZZ"@.
  For Betti numbers at the origin the coefficients must form a field and
  $I\subseteq\mathfrak m$, where $\mathfrak m$ is the ideal of the variables of $S$.
  The presentation-specific methods
  @TO hasMinimalMult@, @TO golodRanks@, and @TO golodBetti@ require
  $I\subseteq\mathfrak m^2$. For the intrinsic property of a
  ring at a rational point use @TO isGolodAInf@.
///

doc ///
Key
 mapComponents
 (mapComponents,List)
 (mapComponents,HashTable,HashTable,ZZ)
 adjacentBurkeComponents
 (adjacentBurkeComponents,HashTable,HashTable,ZZ)
 mapComponents1
 (mapComponents1,HashTable,HashTable,ZZ)
Headline
 describe or construct the signed components of Burke differentials
Usage
 pieces = mapComponents u
 blocks = mapComponents(mR,mM,len)
 adjacent = adjacentBurkeComponents(mR,mM,i)
 adjacent = mapComponents1(mR,mM,i)
Inputs
 u:List
  a nonempty list of integers with algebra indices at least two and a nonnegative final module index
 mR:HashTable
  an $A_\infty$-algebra table returned by @TO aInfinity@
 mM:HashTable
  an $A_\infty$-module table over the algebra encoded by @TT "mR"@
 len:ZZ
  the nonnegative index of the last differential to construct. Zero returns an empty list.
 i:ZZ
  a nonnegative homological degree
Outputs
 pieces:List
  signed consecutive collapses of $u$, each recorded as a sign, two positions, and a target label
 blocks:List
  for each degree from one through @TT "len"@, the list of embedded block maps whose sum is the Burke differential
 adjacent:List
  the lists for $F_i\to F_{i-1}$ and $F_{i+1}\to F_i$, in that order
Description
 Text
  On a tensor $b_1\otimes\cdots\otimes b_t\otimes g$, the Burke differential
  applies one algebra product to consecutive algebra factors or one module
  operation to a final segment ending in $g$. The other factors pass through.
  @TT "mapComponents"@ describes these choices using the degrees of the
  tensor factors. Each entry records the sign, the first and last positions
  acted on (counting from zero), and the resulting degree label.
 Example
  S = QQ[x];
  R = S/ideal(x^3);
  mR = aInfinity R;
  mM = aInfinity(mR,coker vars R);
  mapComponents {2,1}
 Text
  Here the input belongs to $B_2\otimes_S G_1$. The entry
  @TT "{1,1,1,{2,0}}"@ applies the unary differential to $G_1$,
  leaving a tensor in $B_2\otimes_S G_0$ with sign $+1$.
  The entry @TT "{1,0,1,{2}}"@ applies the module action to both factors.
  Its target is $G_2=0$, since the residue field has an $S$-free
  resolution of length one. Only the first possibility contributes.
 Example
  pieces = adjacentBurkeComponents(mR,mM,2);
  d2 = sum(pieces#0); d3 = sum(pieces#1);
  (d2,d3,d2*d3)
 Text
  Summing the components gives multiplication by $x^2$ in degree two and
  by $x$ in degree three. The composite is $x^3$ over $S$ and vanishes
  in $R$, as a differential must. @TT "mapComponents(mR,mM,n)"@ returns
  the component lists in all degrees from one to $n$.
  @TT "mapComponents1"@ is another name for @TT "adjacentBurkeComponents"@.
  At $i=0$ the first list contains the zero map $F_0\to 0$.
SeeAlso
 burkeDifferential
 burkeResolution
 picture
///

doc ///
Key
 burkeResolution
 (burkeResolution, Module, ZZ)
 [burkeResolution,Check]
Headline
 construct the relative bar resolution of a module over a quotient ring
Usage
 F = burkeResolution(M,n)
Inputs
 M:Module
  over a quotient $R=S/I$ of a polynomial ring $S$
 n:ZZ
  last homological degree to include, a nonnegative integer
 Check => Boolean
Outputs
 F:Complex
  free complex over $R$ in homological degrees $0$ through $n$
Description
  Text
   Let $R=S/I$ and let $G$ be an $S$-free resolution of $M$. Passing to
   $R\otimes_S G$ can introduce homology because new relations appear
   when the elements of $I$ become zero. The Burke resolution is the
   $R$-free resolution of $M$ obtained by the relative bar construction.
   It adds terms from an $S$-free resolution $A$ of $R$, using the
   $A_\infty$ products on $A$ and their action on $G$ to define the maps.
  Text
   To form $F_n$, take tensors of any number of positive-degree pieces of
   $A$ followed by one piece of $G$, and extend scalars to $R$. Keep the
   tensors of total degree $n$, counting $A_i$ in degree $i+1$ and $G_j$
   in degree $j$. The differential applies an algebra operation to consecutive
   $A$-factors or a module operation to a final group of factors ending in $G$.
   The operations with one input are the differentials of the two resolutions.
  Text
   In degree two this gives
   $$F_2\cong R\otimes_S\bigl(G_2\oplus(A_1\otimes_S G_0)\bigr).$$
   The first summand supplies the syzygies already present over $S$. The second
   accounts for the equations defining $R$ acting on the generators of $M$.
  Text
   In the following example $I=x_1^2(x_1,x_2,x_3,x_4)$ and
   $M=R/(x_1,x_2,x_3)$. Where do the seven columns of $d_2$ come from?
  Example
   S = ZZ/101[x_1..x_4];
   I = x_1^2*ideal vars S;
   R = S/I;
   M = R^1/ideal(x_1..x_3);
   F = burkeResolution(M,4,Check=>true)
   F.dd_1
  Text
   Here $F_0=R$ maps onto $M$, and $F_1=R(-1)^3$ accounts for its three
   linear relations. Each column of $d_2$ must therefore give a relation
   on the row $(x_1,x_2,x_3)$. We can read the two summands of $F_2$
   separately using @TO extractBlocks@.
  Example
   extractBlocks(F.dd_2,{2})
   extractBlocks(F.dd_2,{2,0})
  Text
   The three columns labeled @TT "{2}"@ are the Koszul relations from $G_2$.
   The first is $(-x_2,x_1,0)^{\mathsf T}$, already a relation over $S$.
   The four columns labeled @TT "{2,0}"@ come from $A_1\otimes_S G_0$.
   Multiplying their polynomial lifts by $(x_1,x_2,x_3)$ gives
   $(x_1^3,x_1^2x_2,x_1^2x_3,x_1^2x_4)$, precisely the four equations
   defining $R$. This accounts for all seven relations.
  Example
   betti F
   betti F == betti res(M,LengthLimit=>4)
  Text
   In homological column two, row zero counts the three Koszul generators
   of internal degree two and row one counts the four equation generators
   of internal degree three. The equality with the minimal Betti table
   shows that no summands cancel in the displayed degrees.
  Text
   @TT "burkeResolution(M,n)"@ computes the global resolution through degree
   $n$, independently of @TO setMaxIdeal@. At $n=0$ it returns
   $F_0=R\otimes_S G_0$ with its shifts and labels. The augmentation
   $F_0\to M$ is understood. With @TT "Check => true"@ the computation
   verifies $d^2=0$ and $H_i(F)=0$ for $0<i<n$. The default is @TT "Check => false"@.
   For a minimal regular local presentation with minimal ambient resolutions,
   the full Burke resolution is minimal precisely when $M$ is a Golod module.
References
 Jesse Burke, @HREF{"https://arxiv.org/pdf/1508.03782#page=10", "Higher Homotopies and Golod Rings"}@, Theorem 3.13.
SeeAlso
 aInfinity
 burkeDifferential
 golodBetti
 picture
 extractBlocks
 displayBlocks
Subnodes
 Check
 picture
 displayBlocks
 extractBlocks
Caveat
  To resolve the stalk at a rational point, pass its ideal $\mathfrak p$ as a third
  argument, as in @TO (burkeResolution,Module,ZZ,Ideal)@. Homogeneous input without a positive heft
  is temporarily regraded and transported back. Rings produced by
  @TT "localRing"@ are not supported.
///

doc ///
Key
 burkeDifferential
 (burkeDifferential, HashTable, HashTable, ZZ)
Headline
 construct one ambient Burke differential
Usage
 d = burkeDifferential(mR,mM,t)
Inputs
 mR:HashTable
  an $A_\infty$-algebra table returned by @TT "aInfinity R"@
 mM:HashTable
  a compatible $A_\infty$-module table over the algebra encoded by @TT "mR"@, with all operations needed in degree $t$
 t:ZZ
  a positive homological degree
Outputs
 d:Matrix
  the map $F_t\to F_{t-1}$ over the ambient polynomial ring $S$
Description
 Text
  The degree-$t$ Burke differential sends each labeled tensor in $F_t$ to
  the sum of the terms obtained by applying a higher product or module
  action. The two-table call assembles its matrix over the ambient ring
  $S$. Reducing the entries modulo the defining ideal $I$ gives
  $d_t:F_t\to F_{t-1}$ over $R=S/I$.
 Text
  For the residue field of $R=\mathbb Q[x,y]/(x^2)$, what are the
  relations on the first differential $(x,y)$? One comes from the
  Koszul complex, and one comes from the equation defining $R$.
 Example
  S = QQ[x,y];
  R = S/ideal(x^2);
  mR = aInfinity R;
  mM = aInfinity(mR,coker vars R);
  d1 = burkeDifferential(mR,mM,1)
  d2 = burkeDifferential(mR,mM,2)
  d1*d2
  (R**d1)*(R**d2) == 0
 Text
  The columns of $d_2$ are $(-y,x)^t$ and $(x,0)^t$. The first maps to
  $-xy+yx=0$ already in $S$. The second maps to $x^2$, explaining the
  second entry of the row $(0,x^2)$. Over $R$ both columns are syzygies.
SeeAlso
 aInfinity
 burkeResolution
 mapComponents
 adjacentBurkeComponents
///

doc ///
Key
 Check
Headline
 verify lifts or test a Burke resolution for exactness
Usage
 F = burkeResolution(M, len, Check => true)
Inputs
 M:Module
 len:ZZ
  last homological degree to include, a nonnegative integer
 Check:Boolean
Outputs
 F:Complex
Description
  Text
   A prefix $F_n\to\cdots\to F_0$ of a free resolution must be a complex
   and be exact at its interior terms. With @TT "Check => true"@,
   @TO burkeResolution@ tests $d^2=0$ and $H_i(F)=0$ for $0<i<n$.
   In the version at a point it checks that homology vanishes after
   localization. At the last term the next differential has not been computed.
  Example
   R = QQ[x]/ideal(x^2);
   F = burkeResolution(coker vars R,2,Check=>true);
   (F.dd_1,F.dd_2)
   (F.dd_1*F.dd_2 == 0, HH_1 F == 0, HH_2 F == 0)
  Text
   Each map is multiplication by $x$. Their composite is zero because
   $x^2=0$, and exactness at $F_1$ follows from $\operatorname{ann}_R(x)=(x)$.
   The third answer is @TT "false"@. The cycle $x\in F_2$ has no incoming
   boundary in the displayed prefix. The full resolution continues with
   another multiplication by $x$.
  Text
   For @TO burkeResolution@ the option defaults to @TT "false"@.
   For @TO aInfinity@, @TO sAInfAlgModel@, and @TO sAInfModModel@ it
   defaults to @TT "true"@ and checks the equations used to lift the
   operations. To verify the identities of a typed object, use @TO checkStasheff@.
Caveat
 The augmentation $F_0\to M$ induces an isomorphism $H_0(F)\cong M$ for
 a resolution. This check tests only the differentials and interior homology.
 A finite prefix can have homology in its terminal degree.
SeeAlso
 burkeResolution
///

doc ///
Key
 picture
 (picture, Complex)
 (picture, Matrix)
 (picture, Module)
 ShowRanks
 [picture, ShowRanks]
Headline
 displays information about the blocks of a map or maps between direct sum modules
Usage
 picture F
 picture m
 picture M
Inputs
 F:Complex
 m:Matrix
  of map between labeled direct sum modules
 M:Module
  a labeled direct sum
Description
  Text
   A matrix between direct sums can be read one summand at a time. The
   column labeled $s$ and row labeled $t$ stand for the component
   $U_s\to V_t$. A dot means that this component is zero, @TT "id"@ that
   it is the identity, and a positive integer gives its rank after reduction
   to the residue field. A star denotes a nonzero component whose residue
   rank is zero or unavailable.
  Text
   Over $R=\mathbb Q[x,y]/(x^2,y^2)$, which components of the fourth
   Burke differential of the residue field survive at the origin?
  Example
   S = QQ[x,y];
   R = S/ideal(x^2,y^2);
   F = burkeResolution(coker vars R,4);
   picture(F.dd_4,ShowRanks=>true)
  Text
   The sole positive entry is $1$, at row @TT "{3,0}"@ and column
   @TT "{2,2,0}"@. The ranks next to the labels are one and four.
   Thus this four-column block surjects onto a one-dimensional space
   over the residue field. It detects a cancellable generator in each
   of the two adjacent degrees. All the stars vanish at the origin.
  Example
   picture(F_2,ShowRanks=>true)
  Text
   For a single module the display shows its identity map. The two diagonal
   identities pick out a rank-one Koszul summand labeled @TT "{2}"@ and
   a rank-two summand labeled @TT "{2,0}"@ coming from $x^2,y^2$.
   For a whole complex, @TT "picture F"@ displays one table per
   differential. A Burke complex constructed at a specified point uses
   that point for residue ranks. A matrix on its own uses the origin
   when evaluation there is available.
SeeAlso
 burkeResolution
 aInfinity
///


doc ///
    Key
     golodBetti
     (golodBetti, Module, ZZ)
   Headline
    list the ranks of the free modules in the resolution of a Golod module
   Usage
    B = golodBetti(M,b)    
   Inputs
    M:Module
     an $R$-module
    b:ZZ
     nonnegative homological degree to which to carry the computation
   Outputs
    B:BettiTally
     the predicted Betti table of a Golod module with these ambient resolutions
   Description
    Text
     How many generators can a minimal $R$-free resolution of $M$ require,
     and in which internal degrees? The Burke resolution gives an upper
     bound because minimizing it cancels free summands in adjacent degrees.
     A Golod module attains this bound in every homological degree.
    Text
     Write $R=S/I$ and assume that $I\subseteq\mathfrak m^2$, where
     $\mathfrak m$ is the maximal ideal of the origin. For minimal $S$-free resolutions $A$ of
     $R$ and $G$ of $M$, set $B_i=A_{i-1}$ for $i\ge 2$ and zero otherwise.
     Counting generators in $R\otimes_S T_S(B)\otimes_S G$ gives the bound
     without computing the differentials. Here $T_S(B)$ is the tensor algebra.
    Example
     S = ZZ/101[a,b,c];
     I = (ideal(a,b,c^2))^2;
     R = S/I;
     k = coker vars R;
     T = golodBetti(k,3)
     T == betti res(k,LengthLimit=>3)
    Text
     Row $r$ in column $i$ counts generators of internal degree $i+r$.
     In column two the entries $6,2,1$ therefore count generators in
     internal degrees two, three, and four. Three of the six quadratic relations are the
     Koszul relations on $a,b,c$. The other three correspond to $a^2,ab,b^2$.
     The remaining generators correspond to $ac^2,bc^2,c^4$. The equality
     verifies that the minimal resolution realizes every predicted generator
     through degree three.
    Text
     When $M$ is the residue field this is the Betti table of the
     Golod-Shamash-Eagon resolution. A local ring admitting a nonzero
     Golod module is Golod. Over a Golod local ring the $d$-th syzygy of
     a finite module $M$ is Golod whenever $d\ge\operatorname{edim}R-\operatorname{depth}M$.
     See @HREF{"https://people.math.sc.edu/kustin/teaching/746/Avramov-Infinite-Free-Resolutions.pdf#page=48", "Avramov, Theorem 5.3.2"}@ for these results of Levin and Lescot.
    Text
     This internal grading is available for homogeneous input with a positive
     heft. For inhomogeneous input or a grading without a positive heft,
     read the column totals or use @TO golodRanks@.
   SeeAlso
    burkeResolution
   Caveat
    Text
     The given presentation must satisfy $I\subseteq\mathfrak m^2$. For
     inhomogeneous input only the column totals are invariant. The displayed
     internal-degree rows are auxiliary. Use @TO golodRanks@ for totals.
///

doc ///
    Key
     golodRanks
     (golodRanks, Module, ZZ)
   Headline
    list the total ranks predicted for a Golod module
   Usage
    L = golodRanks(M,b)
   Inputs
    M:Module
    b:ZZ
     nonnegative homological degree to which to carry the computation
   Outputs
    L:List
   Description
    Text
     Serre's bound compares the Betti numbers of an $R$-module $M$ with
     coefficients that depend only on the resolutions of $M$ and $R$ over the
     ambient regular ring $S$. Write $P_N^S(t)=\sum_{i\ge 0}\beta_i^S(N)t^i$.
     For a minimal presentation $R=S/I$ at the origin, the command returns the
     coefficients through degree $b$ of
     $P_M^S(t)/(1-t(P_R^S(t)-1))$. They bound the actual Betti numbers
     coefficient by coefficient. Equality in every degree characterizes a Golod module.
    Example
     S = QQ[x,y];
     R = S/ideal(x^2,y^2);
     k = coker vars R;
     golodRanks(k,4)
     apply(5,i -> totalBetti(k,i))
    Text
     The predicted ranks are $1,2,3,5,8$. The actual ranks are $1,2,3,4,5$.
     The first three entries agree, but the fourth free module (in degree
     three) needs only four generators. This strict inequality in one degree
     already shows that $k$ is not Golod over this complete intersection.
    Text
     Use @TO golodBetti@ to retain internal degrees. For an inhomogeneous
     presentation the $S$-free resolutions must be minimal at the origin.
     When the grading has no positive heft the method uses temporary
     regrading, as in @TO aInfinity@, and checks that same minimality condition.
   SeeAlso
    golodBetti
    burkeResolution
   Caveat
     The method requires $I\subseteq\mathfrak m^2$ for the maximal ideal
     $\mathfrak m$ of the origin in $S$.
///

doc ///
   Key
    totalBetti
    (totalBetti, Module, ZZ)
   Headline
    compute one local total Betti number from Burke blocks
   Usage
    b = totalBetti(M,i)
   Inputs
    M:Module
    i:ZZ
     nonnegative homological degree
   Outputs
    b:ZZ
   Description
    Text
     The $i$-th Betti number $\beta_i^R(M)=\dim_k\operatorname{Tor}_i^R(M,k)$
     counts the degree-$i$ generators in a minimal resolution at the origin.
     It can be read even from a nonminimal free resolution $F$. Tensor $F$
     with the residue field $k$ and take homology in degree $i$. If
     $\bar d_j=k\otimes_R d_j$, its dimension is
     $\operatorname{rank}F_i-\operatorname{rank}_k\bar d_i-\operatorname{rank}_k\bar d_{i+1}$.
    Example
     S = QQ[x,y];
     R = S/ideal(x^2,y^2);
     k = coker vars R;
     F = burkeResolution(k,4);
     K = R/ideal vars R;
     (rank F_3,rank sub(F.dd_3,K),rank sub(F.dd_4,K))
     totalBetti(k,3)
    Text
     The Burke term has five generators in degree three. All five give
     cycles over $k$, since $\bar d_3$ has rank zero. One is a boundary
     coming from degree four. The four surviving homology classes account
     for the answer $5-0-1=4$.
    Text
     In degree zero this computation gives $\dim_k(M\otimes_R k)$, the
     minimal number of generators of the stalk. The zero module has Betti
     number zero in every degree.
   SeeAlso
    burkeResolution
    golodRanks
   Caveat
     For $R=S/I$ over a field, the origin must be a point of the quotient,
     so $I\subseteq\mathfrak m$ for the ideal of variables $\mathfrak m$.
     This local invariant applies to nonminimal presentations as well.
///

doc ///
Key
 displayBlocks
 (displayBlocks, Matrix)
Headline
 prints a matrix showing the source and target decomposition
Usage
 displayBlocks M
Inputs
 M:Matrix
  with source and target labeled direct sums of free modules
Description
  Text
   A Burke differential contains maps of different origins side by side.
   If $f:\bigoplus_s U_s\to\bigoplus_t V_t$, the block in row $t$ and
   column $s$ is the actual matrix of $\pi_t f\iota_s$, with $\iota_s$
   the inclusion and $\pi_t$ the projection. This display lets us see
   which relations come from the ambient ring and which arise in the quotient.
  Example
   S = QQ[x,y];
   R = S/ideal(x^2,y^2);
   F = burkeResolution(coker vars R,2);
   d2 = F.dd_2
   displayBlocks d2
  Text
   Both blocks have target @TT "{1}"@, the free module on $e_x,e_y$.
   The column labeled @TT "{2}"@ is $(-y,x)^t$, the Koszul relation on
   $x,y$. The two columns labeled @TT "{2,0}"@ are $(x,0)^t$ and
   $(0,y)^t$. Under the first differential $(x,y)$, these give the
   defining quadrics $x^2$ and $y^2$, which vanish over $R$.
   In a source label the final entry is a degree in the module resolution,
   and the preceding entries are degrees in the shifted algebra resolution.
SeeAlso
 picture
 burkeResolution
 extractBlocks
///

doc ///
Key
 extractBlocks
 (extractBlocks, Matrix, List)
 (extractBlocks, Matrix, List, List)
Headline
 displays components of a map in a labeled complex
Usage
 M = extractBlocks(f, sour)
 M = extractBlocks(f, tar, sour)
Inputs
 f:Matrix
  a map between labeled direct sums
 sour:List
  a list of integers labeling one source summand of $f$, or a list of such labels
 tar:List
  one or more labels for the target summands of $f$
Outputs
 M:Matrix
  the submatrix specified by @TT "tar"@ and @TT "sour"@
Description
  Text
   A labeled source summand $U_s$ of a differential $f:U\to V$ maps to
   $V$ by restriction along its inclusion. Choosing a target summand
   $V_t$ as well projects that image to $V_t$. This is useful for
   isolating just the contribution of one higher operation.
  Text
   For the residue field of $R=\mathbb Q[x,y]/(x^2,y^2)$, isolate the
   component of $d_4$ that multiplies two degree-two algebra inputs.
  Example
   S = QQ[x,y];
   R = S/ideal(x^2,y^2);
   F = burkeResolution(coker vars R,4);
   col = extractBlocks(F.dd_4,{2,2,0});
   col_{1}
   block = extractBlocks(F.dd_4,{3,0},{2,2,0})
  Text
   The four columns correspond to the four ordered pairs of generators
   for $x^2,y^2$, tensored with the degree-zero module generator. The
   mixed pair in column one, counting from zero, maps to
   $(-1,0,y,0,0)^{\mathsf T}$ in the full target. Its first entry
   belongs to the algebra summand labeled @TT "{3,0}"@ and the remaining
   four to the summand labeled @TT "{2,1}"@. Projection to
   @TT "{3,0}"@ selects one row, $(0,-1,1,0)$. The equal-input products
   vanish and the mixed products give opposite generators. In particular
   this component survives reduction to the residue field.
  Example
   extractBlocks(F.dd_4,{3,0},{{2,2,0},{2,2}})
  Text
   The extra source label appends two zero columns. Acting on the
   summand with a single algebra input and a degree-two module input
   gives no component in the specified target. Lists of labels select
   the summands in the order given.
SeeAlso
   burkeResolution
   picture
///

doc ///
Key
 isLocallyMinimal
 (isLocallyMinimal, Complex)
Headline
 Tests whether a complex is minimal at the origin
Usage
 h = isLocallyMinimal C
Inputs
 C : Complex
Outputs
 h : Boolean
Description
 Text
  A free resolution is minimal at the origin when all differentials have
  entries in the maximal ideal there. Equivalently, every differential
  becomes zero on tensoring with the residue field. A unit entry instead
  splits off two copies of the ring linked by an isomorphism.
 Example
  S = QQ[x,y];
  C = complex koszul vars S;
  D = complex {id_(S^1)};
  E = C ++ D;
  E.dd_1
  (isLocallyMinimal C,isLocallyMinimal E)
 Text
  The first row of $d_1$ contains $x,y$, the generators of the maximal
  ideal from the Koszul complex. The second row has a $1$ in the last
  column, coming from the extra complex $S\xleftarrow{1}S$. Removing
  that pair preserves homology and recovers $C$. This explains why $C$
  is minimal and $E$ is not.
SeeAlso
 hasMinimalMult
///

doc ///
Key
 isLocallyAcyclic
 (isLocallyAcyclic, Complex)
Headline
 Tests whether strict interior homology vanishes at the origin
Usage
 h = isLocallyAcyclic C
Inputs
 C : Complex
Outputs
 h : Boolean
Description
 Text
  Exactness at the origin asks whether each cycle becomes a boundary
  after denominators nonvanishing at the origin are allowed. For a finite
  complex $C$, this command checks $d^2=0$ and tests
  $H_i(C)_{\mathfrak m}=0$ for $\min C<i<\max C$, where $\mathfrak m$
  is the ideal of the variables. A truncated resolution can have homology
  at either endpoint even when its interior is exact.
 Text
  Consider the three-term complex $S\xleftarrow{0}S\xleftarrow{f}S$.
  Its middle homology is $S/(f)$. The answer therefore depends on
  whether the equation $f=0$ passes through the origin.
 Example
  S = QQ[x,y];
  C = f -> complex {map(S^1,S^1,0),map(S^1,S^1,{{f}})};
  (ann HH_1 C(x-1),isLocallyAcyclic C(x-1))
  (ann HH_1 C(x),isLocallyAcyclic C(x))
 Text
  The first homology module is supported on the line $x=1$. At the
  origin $x-1$ is a unit, so that homology vanishes. The second is
  supported on $x=0$, which contains the origin, and survives localization.
  Shifting the complex preserves this test on the interior degrees.
SeeAlso
 isLocallyMinimal
 burkeResolution
///

doc ///
Key
 hasMinimalMult
 (hasMinimalMult,Ideal)
 (hasMinimalMult,Ideal,ZZ)
 (hasMinimalMult,Ideal,InfiniteNumber)
 (hasMinimalMult,Ring)
 (hasMinimalMult,Ring,InfiniteNumber)
 (hasMinimalMult,Ring,ZZ)
Headline
 Determines if the A-infinity multiplication is minimal
Usage
 hasMinimalMult R
 hasMinimalMult (R,n)
 hasMinimalMult I
 hasMinimalMult (I,n)
Inputs
 R : Ring
  the minimally presented quotient ring to test at the origin
 I : Ideal
  an ideal $I$ in a polynomial ring $S$, specifying the quotient $S/I$
 n : ZZ
  a positive integer or @TT "infinity"@ bounding the arity of the operations. The default is two.
Outputs
 h : Boolean
   whether the $A_\infty$ multiplication is minimal through the specified arity
Description
  Text
   Over a minimal regular presentation $R=S/I$ at the origin, a higher
   product on the positive-degree part of the ambient resolution $A$ is
   minimal if its entries lie in the maximal ideal $\mathfrak m$ of $S$.
   After tensoring $A$ with $k=S/\mathfrak m$ the operation is then zero.
   In arity two this says that products of positive-degree elements of
   $\operatorname{Tor}^S(R,k)$ vanish. This command tests the products of
   arities two through $n$, with $n=2$ by default.
  Example
   S = QQ[x,y];
   R = S/ideal(x^2,y^2);
   mR = aInfinity R;
   E = (mR#"resolution")_2;
   mR#{2,2} * (E_0 ** E_1)
   hasMinimalMult(R,2)
  Text
   The two generators of this complete intersection multiply to minus
   the basis vector of the next Koszul term in the shifted convention.
   Its coefficient $-1$ survives modulo $(x,y)$, so the binary product
   already fails the test.
  Example
   use S;
   T = S/ideal(x^2,x*y);
   mT = aInfinity T;
   V = (mT#"resolution")_2;
   mT#{2,2} * (V_0 ** V_1)
   hasMinimalMult(T,2)
  Text
   Here the mixed product has coefficient $-x$, which vanishes over
   the residue field. The opposite mixed product has coefficient $x$ and
   both squares are zero, so the answer is @TT "true"@.
   At $n=1$ there are no products to test. Use @TT "infinity"@ to test
   all arities or @TO isGolodAInf@ to test Golodness from an arbitrary
   presentation.
SeeAlso
   isGolodAInf
///

doc ///
Key
 isGolodAInf
 (isGolodAInf,Ideal)
 (isGolodAInf,Ring)
 (isGolodAInf,Ring,Ideal)
 (isGolodAInf,Ideal,Ideal)
Headline
 test whether a local ring at a rational point is Golod
Usage
 h = isGolodAInf R
 h = isGolodAInf I
 h = isGolodAInf(R,p)
 h = isGolodAInf(I,p)
Inputs
 R : Ring
  a polynomial ring or its quotient over a field
 I : Ideal
  the defining ideal of the quotient in its polynomial ambient ring
 p : Ideal
  a closed rational point in the ambient ring or its quotient, defaulting to the origin
Outputs
 h : Boolean
  whether the local ring of the quotient at the specified point is Golod
Description
  Text
   The Betti number $\beta_i^T(k)$ counts the generators in degree $i$ of a
   minimal resolution of the residue field of a local ring $T$. Serre's
   bound predicts the largest possible Betti numbers from a minimal regular
   presentation of $T$. The ring is Golod when it attains that bound in
   every degree. This command tests $T=R_{\mathfrak p}$ at the specified
   rational point, or at the origin if no point is given.
  Example
   S = QQ[x,y];
   R = S/ideal((x-1)^2,(y+2)^2);
   isGolodAInf(R,ideal(x-1,y+2))
   T = S/ideal(S_0^2,S_1^2);
   kT = coker vars T;
   (golodRanks(kT,3), apply(4,i -> totalBetti(kT,i)))
  Text
   Translation takes $(1,-2)$ to the origin and identifies the local ring
   with the complete intersection defined by $x^2,y^2$. The first list
   gives the bound $(1,2,3,5)$ and the second the actual ranks $(1,2,3,4)$.
   Four generators suffice in degree three, which explains the answer
   @TT "false"@.
  Text
   A change of presentation can disguise a Golod ring. Here the linear
   equation eliminates $w$ and leaves the square-zero algebra in two variables.
  Example
   S = QQ[w,v,t];
   R = S/ideal(w-v^2,v^2,v*t,t^2);
   T = QQ[h,j];
   (sub(S_0,R), gens trim ideal vars R)
   (isGolodAInf R, isGolodAInf(T/(ideal vars T)^2))
  Text
   In $R$ the image of $w$ is zero. The displayed row generates its
   maximal ideal with $t,v$, and their pairwise products vanish.
   In either presentation the maximal ideal is a two-dimensional vector
   space annihilated by itself. Each syzygy of the residue field therefore
   needs twice as many generators as the preceding one. The ranks
   $1,2,4,8,\ldots$ attain the bound, explaining both answers.
  Text
   The next Artinian ring is based on an example of Roos and Katthän.
  Example
   kk = ZZ/101;
   S = kk[x,y,z,u];
   I = ideal(u^3, x*y^2, (x+y)*z^2, x^2*u+z*u^2, y^2*u+x*z*u, y^2*z+y*z^2);
   J = trim (I + (ideal vars S)^6);
   hasMinimalMult(quotient J, 2)
   isGolodAInf quotient J
  Text
   The binary products vanish over the residue field. The second test
   returns @TT "false"@ because the full Golod condition also involves
   higher operations. Checking binary multiplication alone would miss this example.
  Text
   The computation translates the chosen point to the origin and removes
   redundant variables when possible. It tests the higher operations on a
   minimal ambient resolution or uses the finite Betti-number criterion in
   Burke, Corollary 6.10, when the supplied resolution or presentation
   is nonminimal. Regular local rings and hypersurfaces are recognized
   directly.
SeeAlso
 hasMinimalMult
 aInfinity
Caveat
  The two-argument form computes with the given rational point independently
  of point choices in other computations. The Betti-number criterion can
  require larger free modules than the direct test on higher products.
///

doc ///
Key
 oppositeAInfinityAlgebra
 (oppositeAInfinityAlgebra, HashTable)
 [oppositeAInfinityAlgebra, LengthLimit]
Headline
 construct the opposite of an A-infinity algebra
Usage
 mRop = oppositeAInfinityAlgebra mR
 mRop = oppositeAInfinityAlgebra(mR, LengthLimit => n)
Inputs
 mR : HashTable
  an $A_\infty$-algebra structure produced by @TO aInfinity@
 LengthLimit => ZZ
  retain higher operations whose key entries have total sum at most this nonnegative integer
Outputs
 mRop : HashTable
  the opposite $A_\infty$-algebra structure on the same shifted resolution
Description
 Text
  In an opposite algebra the product of $u$ and $v$ is obtained by
  multiplying $v$ by $u$. The $A_\infty$ version reverses the inputs of
  every higher product, with the sign dictated by their degrees. This is
  the algebra that acts from the left on the dual of a left module.
 Example
  S = QQ[a,b,c];
  R = S/(ideal(a)*ideal(a,b,c));
  mR = aInfinity R;
  mRop = oppositeAInfinityAlgebra(mR, LengthLimit => 4);
  E = (mR#"resolution")_2;
  u = E_1; v = E_2;
  mR#{2,2} * (v ** u)
  mRop#{2,2} * (u ** v)
 Text
  The first column gives $m_2(v,u)=-cf_0+bf_1$ in the basis
  $f_0,f_1,f_2$ of the shifted degree-three term. The second gives
  $m_2^{\mathrm{op}}(u,v)=cf_0-bf_1$. Both inputs have shifted degree
  two, so reversal contributes a minus sign in the package convention.
 Text
  In general, for $b_1,\ldots,b_t$ of shifted degrees $u_1,\ldots,u_t$,
  $m_t^{\mathrm{op}}(b_1,\ldots,b_t)=(-1)^\epsilon m_t(b_t,\ldots,b_1)$
  with $\epsilon=t-1+\sum_{i<j}u_i u_j$. Reversing twice recovers the
  original operation. @TT "LengthLimit"@ bounds the sum of the input
  degrees of higher products. The bound four above includes the displayed
  binary product. Every bound retains the unary differential.
SeeAlso
 aInfinity
 dualAInfinityModule
 dualAInfinityStructure
///

doc ///
Key
 dualAInfinityModule
 (dualAInfinityModule, HashTable, HashTable)
 [dualAInfinityModule, LengthLimit]
Headline
 dualize the operations of an A-infinity module
Usage
 mDual = dualAInfinityModule(mR,mM)
 mDual = dualAInfinityModule(mR,mM,LengthLimit => n)
Inputs
 mR : HashTable
  an $A_\infty$-algebra structure produced by @TO aInfinity@
 mM : HashTable
  a left $A_\infty$-module structure over the algebra encoded by @TT "mR"@
 LengthLimit => ZZ
  retain higher dual operations whose key entries have total sum at most this nonnegative integer
Outputs
 mDual : HashTable
  the raw left $A_\infty$-module structure on the shifted dual complex
Description
 Text
  How does an algebra act on the dual of a module? Fixing the algebra
  inputs of a module operation gives a linear map $f$ between two module
  terms. On a functional $\lambda$, the dual action is precomposition
  $\lambda\mapsto\lambda\circ f$, with the graded sign. Composition
  reverses order, so the opposite algebra acts on the dual.
 Text
  For $R=S/(x^2)$ the ambient resolution of the residue field is the
  Koszul complex $A$ on $x,y,z$. Fix the algebra generator for the
  equation $x^2$ and compare its action $A_2\to A_3$ with the dual action.
 Example
  S = QQ[x,y,z];
  R = S/ideal(x^2);
  mR = aInfinity R;
  mM = aInfinity(mR,coker vars R);
  mDual = dualAInfinityModule(mR,mM,LengthLimit => 3);
  mM#{2,2}
  mDual#{2,0}
 Text
  The row $(0,0,x)$ sends the third basis vector of $A_2$ to $x$ times
  the generator of $A_3$. Precomposing the dual generator of $A_3^\vee$
  with that map gives the functional taking values $0,0,x$ on the three
  basis vectors of $A_2$. These are the entries of the displayed column.
  Thus the dual action carries $H_0=A_3^\vee$ into $H_1=A_2^\vee$.
 Text
  For an ambient resolution $A$ of length $p$, the dual has terms
  $H_j=\operatorname{Hom}_S(A_{p-j},S)$. The input degrees
  $(u_t,\ldots,u_1,i_0)$ of an original operation become
  $(u_1,\ldots,u_t,j)$ with $i_0=p-j-\sum_{r=1}^t u_r+1$.
  The sign is $(-1)^\epsilon$ with
  $\epsilon=\sum_{r=1}^t\bigl(\binom{u_r+1}{2}+1\bigr)$.
 Text
  @TT "\"resolution\""@ holds the shifted dual complex. The keys
  @TT "\"module\""@ and @TT "\"sourceModule\""@ identify the original
  module. @TT "LengthLimit"@ bounds the higher operation keys and retains
  every unary differential. Use @TO dualAInfinityStructure@ to obtain the
  opposite algebra and the normalization shift together with the dual.
SeeAlso
 aInfinity
 oppositeAInfinityAlgebra
 dualAInfinityStructure
///

doc (///
Key
 dualAInfinityStructure
 (dualAInfinityStructure, HashTable)
 (dualAInfinityStructure, HashTable, HashTable)
 [dualAInfinityStructure, LengthLimit]
Headline
 construct the dual A-infinity module over the opposite algebra
Usage
 mDual = dualAInfinityStructure(mR,mM)
 mDual = dualAInfinityStructure mR
 mDual = dualAInfinityStructure(mR,mM,LengthLimit => n)
Inputs
 mR : HashTable
  an $A_\infty$-algebra structure produced by @TO aInfinity@
 mM : HashTable
  a left $A_\infty$-module structure over the algebra encoded by @TT "mR"@
 LengthLimit => ZZ
  retain higher output operations whose key entries have total sum at most this nonnegative integer
Outputs
 mDual : HashTable
  a dual $A_\infty$-module together with its opposite algebra and normalization shift
Description
 Text
  Dualizing an $S$-free resolution $A$ of an $R$-module $M$ reverses
  its terms. If $A$ has length $p$, the dual term in degree $j$ is
  $H_j=\operatorname{Hom}_S(A_{p-j},S)$. The result records the dual
  operations, the opposite algebra acting on them, and the shift that
  places $\operatorname{Ext}_S^q(M,S)$ in normalized homological degree
  $\dim S-q$. For $M=R$ this gives the grading of the dualizing complex of $R$.
 Text
  Start with the regular module of the hypersurface $R=S/(x^2)$. Its
  ambient resolution is the two-term complex with differential $x^2$.
 Example
  S = QQ[x,y,z];
  R = S/ideal(x^2);
  mR = aInfinity R;
  mDual = dualAInfinityStructure(mR,LengthLimit => 3);
  (mDual#{1}, mDual#{2,0})
  mDual#"normalizationShift"
 Text
  The first matrix is multiplication by $x^2$ on the dual complex.
  Its cokernel is $\operatorname{Ext}^1_S(R,S)\cong R$ up to an internal
  shift. The second matrix is the action of the algebra generator
  corresponding to $x^2$. It carries the generator of $H_0$ to the
  generator of $H_1$. This accounts for the entry $1$. The integer $2$
  is $\dim S-p=3-1$, so the cokernel in $H_0$ contributes homology in
  normalized degree two, the dimension of the hypersurface.
 Text
  A single algebra table asks for the dual of the regular module. Pass a
  second table to dualize another module over the same algebra. In either
  case, @TT "\"algebra\""@ holds the opposite algebra, @TT "\"resolution\""@
  holds $H$, and @TT "\"normalizationShift\""@ gives $\dim S-p$.
  The operation keys use the nonnegative degrees of $H$.
 Text
  To minimize the dual, convert its complete table with the stored
  opposite algebra. The equivalence minimizes the underlying $S$-complex.
  Transferring along it gives the higher module actions on the target.
 Example
  d = dualAInfinityStructure mR;
  H = sAInfMod(d#"algebra",d);
  E = minimizingEquivalence H;
  N = homotopyTransfer E;
  (complex N).dd_1
  (isWellDefined E, isWellDefined N)
 Text
  The entry $x^2$ lies in the homogeneous maximal ideal, so this
  differential has no unit to cancel. The two checks verify the chain
  homotopy equivalence and the module identities over the opposite algebra.
/// | (if DGAlgebras.Dictionary#?"taylorComplexDGA" then ///
 Text
  For a dual with actual cancellations, take the Taylor resolution $C$ of
  Avramov's ring. Lift the regular module action to $C$ and give the dual
  constructor the resulting operation table, its module $R$, and its resolution $C$.
 Example
  S = QQ[x,y,z,w];
  fs = {x^2,x*y,y*z,z*w,w^2};
  R = S/ideal fs; P = aInfinity R;
  C = complex aInfAlg taylorComplexDGA fs
  L = sAInfModModel(sAInfAlg P,R^1,C,Check=>true);
  actions = hashTable join(pairs (L#"mm"),{"module"=>R^1,"resolution"=>C});
  d = dualAInfinityStructure(P,actions);
  H = sAInfMod(d#"algebra",d); E = minimizingEquivalence H;
  for U in {source E,target E} list apply(0..5,j -> rank U_j)
  d#"normalizationShift"
 Text
  The dual ranks $(1,5,10,10,5,1)$ fall to $(0,1,4,7,5,1)$.
  In particular the entire degree-zero term cancels. The Taylor
  resolution has length five over a four-variable ring, so the
  normalization shift is $4-5=-1$. The surviving degree-one term
  represents degree zero after normalization.
 Example
  N = aInfMod homotopyTransfer E;
  V = complex N; F = (complex(N#"algebra"))_1;
  n = aInfOperation N; v = (V_1)_0;
  n_3(F_2,F_4,v)
  (isWellDefined E, isWellDefined N, checkStasheff(N,3))
 Text
  The column is minus the first basis vector of $V_4$. Thus the third
  and fifth degree-one algebra generators act together on $v$ by a
  nonzero ternary operation after cancellation. The last check evaluates
  the arity-three module identities for all inputs.
/// else "") | ///
 Text
  The one-input form requires a complete finite algebra table even if
  the dual output is truncated. A low-degree dual operation can depend
  on a source operation near the top of the resolution. In the two-input
  form, the method checks that the source contains the operations needed
  for the requested @TT "LengthLimit"@.
  For a homological cutoff on the module to be minimized, compute the
  complete dual table $D$ and use @TT "sAInfMod(D#\"algebra\",D,LengthLimit=>N)"@.
  This retains module terms through degree $N$. The dual table's own
  @TT "LengthLimit"@ instead bounds the sum of the entries in a higher-operation key.
SeeAlso
 aInfinity
 oppositeAInfinityAlgebra
 dualAInfinityModule
 dualizingComplexViaAInfinity
 minimizingEquivalence
 homotopyTransfer
///)

doc ///
Key
 dualizingComplexViaAInfinity
 (dualizingComplexViaAInfinity, PolynomialRing)
 (dualizingComplexViaAInfinity, Ideal)
 (dualizingComplexViaAInfinity, QuotientRing)
 [dualizingComplexViaAInfinity, Bounded]
 [dualizingComplexViaAInfinity, LengthLimit]
 [dualizingComplexViaAInfinity, Check]
 [dualizingComplexViaAInfinity, VerifyComplex]
Headline
 construct a normalized dualizing complex using A-infinity structures
Usage
 D = dualizingComplexViaAInfinity R
 D = dualizingComplexViaAInfinity I
 F = dualizingComplexViaAInfinity(R, Bounded => false, LengthLimit => n)
Inputs
 R : Ring
  a polynomial ring or its quotient over a field or over $\mathbb{Z}$
 I : Ideal
  an ideal in a supported polynomial ring, specifying the quotient $S/I$
 Bounded => Boolean
  whether to return the bounded model, which is the default
 LengthLimit => ZZ
  in free mode, a nonnegative final normalized homological degree, at least $\dim S-p$ where $p$ is the length of the ambient resolution
 Check => Boolean
  verify the lifts in the $A_\infty$ construction
 VerifyComplex => Boolean
  verify that the assembled Burke differentials square to zero
Outputs
 D : Complex
  a normalized dualizing complex or a finite free prefix of one
Description
 Text
  Which Ext modules do the equations of $R=S/I$ contribute? If $S$ is a
  polynomial ring of dimension $d$, the normalized dualizing complex $D$
  is the $R$-complex representing $\mathbf{R}\operatorname{Hom}_S(R,S)[d]$.
  Its homology in degree $i$ is $\operatorname{Ext}^{d-i}_S(R,S)$.
  The command uses the dual higher operations to assemble an $R$-complex,
  so these Ext modules can be read directly as homology over $R$.
 Text
  For a hypersurface $R=S/(x^2)$ the ambient resolution has just the
  one map $S\xrightarrow{x^2}S$, up to internal shifts. Dualizing gives
  the same map, with cokernel $R$ in Ext degree one.
 Example
  S = QQ[x,y,z];
  R = S/ideal(x^2);
  D = dualizingComplexViaAInfinity R
  (prune HH_2 D, prune HH_3 D)
 Text
  The right-hand term in degree three is the cokernel of the identity,
  hence zero. The remaining copy of $R$ in degree $3-1=2$ accounts
  for the two homology modules. Thus the shift puts the canonical module in the
  dimension of the hypersurface.
 Text
  For the running ring $R=S/(a^2,ab,ac)$ the radical is $(a)$, but the
  class of $a$ is a nonzero element annihilated by the maximal ideal.
  What does the dualizing complex see of this embedded point?
 Example
  S = QQ[a,b,c];
  I = ideal(a)*ideal(a,b,c);
  associatedPrimes I
  R = S/I;
  D = dualizingComplexViaAInfinity R;
  (presentation prune HH_0 D, presentation prune HH_2 D)
 Text
  The associated primes are the plane ideal $(a)$ and the origin
  $(a,b,c)$. The row $(c,b,a)$ presents $H_0(D)\cong R/(a,b,c)$, so
  this homology is supported at the embedded origin. The row $(a)$
  presents $H_2(D)\cong R/(a)$, supported on the plane. Here and below
  the displayed modules can carry internal shifts.
 Text
  Lower homology can also come from a component of smaller dimension.
  Take the reduced union of the plane $x=0$ and the line $y=z=0$.
 Example
  S = QQ[x,y,z];
  I = intersect(ideal(x),ideal(y,z));
  radical I == I
  minimalPrimes I
  R = S/I;
  D = dualizingComplexViaAInfinity R;
  (presentation prune HH_1 D, presentation prune HH_2 D)
 Text
  The equality $\sqrt{I}=I$ verifies that the union is reduced. Its
  minimal primes $(x)$ and $(y,z)$ define the plane and the line.
  The two presentations give $H_1(D)\cong R/(y,z)$ on the line and
  $H_2(D)\cong R/(x)$ on the plane. Both minimal components thus appear
  in the homological degrees given by their dimensions.
 Text
  The default bounded model replaces the acyclic free tail by a cokernel.
  To inspect the free differentials themselves, use @TT "Bounded => false"@
  and specify the last normalized homological degree with @TT "LengthLimit"@.
  Omitting the next differential can introduce homology in that last
  degree. Normalization here concerns homological degree only. For $R=S$
  the result consists of one copy of $S$ in degree $d$, written
  @TT "(complex {S^1})[-d]"@ in Macaulay2.
SeeAlso
 dualAInfinityStructure
 aInfinity
Caveat
  The default bounded result is a dualizing complex. With
  @TT "Bounded => false"@ the result is only a finite free prefix and may
  have spurious terminal homology. Normalization is ungraded, so no internal
  canonical-module twist is supplied. The ambient polynomial ring must be
  over a field or $\mathbb{Z}$, and rings produced by @TT "localRing"@ are not
  supported.
///

--Boundary cases: 1 variable, ring as module.

TEST ///
--ring and module have pdim 1
S = QQ[t]
R = S/t^3
M = R^1/t^2
F = burkeResolution(M, 5)
assert (0 == F.dd^2 and all(length F -1 , i-> 0 == HH_(i+1) F));

--resolution of the ring as module
M = R^1
F = burkeResolution(M,5) -- a nonminimal resolution!
assert (0 == F.dd^2 and all(length F -1 , i-> 0 == HH_(i+1) F));

--ring is Golod, module is pdim 1
S = ZZ/101[s,t,u,v]
R = S/(s*ideal(s,t,u,v))
M = R^1/s
F = burkeResolution(M,5, Check=>false)
assert (0 == F.dd^2 and all(length F -1 , i-> 0 == HH_(i+1) F));
///

TEST ///
debug needsPackage "AInfinity"
u = {2,2,3}
assert(mapComponents u =={{1, 2, 2, {2, 2, 2}}, {1, 0, 1, {3, 3}}, {1, 0, 2, {6}}, {1, 1, 2, {2, 4}}})
///

TEST ///
--case of rings and/or modules whose projective dimension over S is 1.
S = ZZ/101[a,b,c]
R = S/(ideal a)
mR = aInfinity R
assert (#select(keys mR, k -> class k === List) == 1)
use S
R = S/(ideal(a)*ideal(a,b,c))
Y = R^1/a
mR = aInfinity R
F = burkeResolution(Y,8)
assert(F.dd^2 == 0)
assert(all(7, i-> prune HH_(i+1)F == 0))
///

TEST ///
kk = ZZ/101
S = kk[a,b,c]
R = S/((ideal a^2)*ideal(a,b,c)) -- a simple 3 variable Golod ring
K = koszul vars R
M = coker K.dd_2
F = res(M, LengthLimit => 5)
N = coker F.dd_5 ;
mA = aInfinity R;
mG = aInfinity(mA,N);
assert(betti burkeResolution(N,5) == betti res (N, LengthLimit => 5))
assert(F.dd^2 == 0)
assert all(length F -1, i-> prune HH_(i+1)F == 0)
///

TEST ///
kk = ZZ/101
S = kk[x,y]
R = S/ideal"xy"
mR = aInfinity R
mG = aInfinity(mR,coker vars R,Check=>true)
N = coker vars R
F = burkeResolution(N, 5)
assert(F.dd^2 == 0)
assert all(length F -1, i-> prune HH_(i+1)F == 0)
assert(betti burkeResolution(N,5) == betti res (N, LengthLimit => 5))
///

TEST ///
-- multigraded example
kk = ZZ/101
S = kk[x,y,u,v,Degrees => {{1,0},{1,0},{0,1},{0,1}}]
R = S/ideal"xu-yv"
mR = aInfinity R
mG = aInfinity(mR,coker vars R,Check=>true)
N = coker vars R
F = burkeResolution(N, 6)
assert(isHomogeneous F)
assert(F.dd^2 == 0)
assert all(length F -1, i-> prune HH_(i+1)F == 0)
assert(betti burkeResolution(N,6) == betti res (N, LengthLimit => 6))
///

TEST ///
-- weighted positively graded Golod example
kk = ZZ/101
S = kk[a,b,c, Degrees => {1,2,3}]
R = S/(ideal(a^2)*ideal(a,b,c))
M = coker vars R
mR = aInfinity R
assert all(select(keys mR, k -> class k === List), k -> isHomogeneous mR#k)
assert hasMinimalMult R
F = burkeResolution(M, 6)
assert isHomogeneous F
assert(F.dd^2 == 0)
assert all(length F -1, i-> prune HH_(i+1)F == 0)
assert(betti F == betti res(M, LengthLimit => 6))
assert(golodBetti(M,6) == betti res(M, LengthLimit => 6))
///

TEST ///
-- weighted complete intersection: homogeneous but not Golod
kk = ZZ/101
S = kk[a,b,c, Degrees => {1,2,3}]
R = S/ideal(a^4+b^2, b^3+c^2)
mR = aInfinity(R, Order => 2)
assert all(select(keys mR, k -> class k === List), k -> isHomogeneous mR#k)
assert not hasMinimalMult(R,2)
F = burkeResolution(coker vars R, 4)
assert isHomogeneous F
assert(F.dd^2 == 0)
assert all(length F -1, i-> prune HH_(i+1)F == 0)
///

TEST ///
-- multigraded module with explicit twists
kk = ZZ/101
S = kk[x,y,u,v, Degrees => {{1,0},{1,0},{0,1},{0,1}}]
R = S/(x*ideal(x,y,u,v))
M = coker map(R^{{0,0}}, R^{{-1,0},{0,-1}}, matrix{{x,u}})
F = burkeResolution(M, 4)
assert isHomogeneous F
assert(F.dd^2 == 0)
assert all(length F -1, i-> prune HH_(i+1)F == 0)
assert(betti F == betti res(M, LengthLimit => 4))
///

TEST ///
-- globally exact inhomogeneous input, with local invariants at the origin
S = QQ[x,y,z]
R = S/ideal(x^2-y^3)
mR = aInfinity R
assert isLocallyMinimal mR#"SResolution"
M = coker vars R
F = burkeResolution(M, 3, Check => true)
assert(F.dd^2 == 0)
assert(totalBetti(M,1) == 3)
assert(totalBetti(M,2) == 4)
///

TEST ///
-- A quotient by zero has no algebra bars; Burke reduces to the ambient
-- free resolution and remains zero after its projective dimension.
S = QQ[x,y]
R = S/ideal(0_S)
M = coker vars R
mR = aInfinity R
assert(length mR#"SResolution" == 0)
assert(length mR#"resolution" == 0)
F = burkeResolution(M,4,Check => true)
assert(F.dd^2 == 0)
assert(apply(5,i -> rank F_i) == {1,2,1,0,0})
assert(golodRanks(M,0) == {1})
assert(golodRanks(M,4) == {1,2,1,0,0})
assert(apply(5,i -> totalBetti(M,i)) == {1,2,1,0,0})
///

TEST ///
-- Intrinsic Golodness survives polynomial elimination; relative bounds keep the input presentation.
S = QQ[x,y,z]
R = S/ideal(x-y^2,y-z^2)
M = coker vars R
assert(not isSubset(ideal R,(ideal vars S)^2))
assert(try (hasMinimalMult R; false) else true)
assert isGolodAInf R
assert(try (golodRanks(M,4); false) else true)
assert(try (golodBetti(M,4); false) else true)
assert(apply(5,i -> totalBetti(M,i)) == {1,1,0,0,0})
///

TEST ///
-- option bounds fail before construction
S = QQ[x,y]
R = S/ideal(x^2-y^3)
M = coker vars R
assert(try (aInfinity(R, LengthLimit => -1); false) else true)
assert(try (aInfinity(R, Order => 0); false) else true)
assert(try (aInfinity(M, LengthLimit => -1); false) else true)
assert(try (aInfinity(M, Order => -2); false) else true)
F0 = burkeResolution(M, 0, Check=>true)
assert(min F0 == 0 and max F0 == 0 and F0_0 == (burkeResolution(M,1))_0)
assert(try (burkeResolution(M, -1); false) else true)
assert(try (golodRanks(M, -1); false) else true)
assert(try (golodBetti(M, -1); false) else true)
assert(try (totalBetti(M, -1); false) else true)
///

TEST ///
-- Order caps algebra and module arity
debug needsPackage "AInfinity"
arityMax := h -> max apply(select(keys h, k -> class k === List), k -> #k)
S = ZZ/101[w,x,y,z]
R = S/ideal(w^2,x^2,y^2,z^2)
assert(arityMax aInfinity(R, Order => 1) <= 1)
assert(arityMax aInfinity(R, Order => 2) <= 2)
assert(arityMax aInfinity R > 2)
S = ZZ/101[a,b,c]
R = S/(a^2*ideal(a,b,c))
M = coker vars R
mR1 = aInfinity(R, Order => 1)
assert(try (aInfinity(mR1, M, Order => 3); false) else true)
assert(arityMax aInfinity(mR1, M, Order => 1) <= 1)
assert(arityMax aInfinity(M, Order => 2) <= 2)
assert(arityMax aInfinity(M, Order => 3) <= 3)
///

TEST ///
-- homogeneous global paths without a positive heft use a harmless regrading
S = QQ[a,b, Degrees => {0,1}]
R = S/ideal(a^2)
M = coker vars R
assert(isHomogeneous R)
assert(heft S === null)
mGlobal = aInfinity R
assert(mGlobal#"positiveRegrading")
mModule = aInfinity(mGlobal,M)
assert(mModule#"positiveRegrading")
Fglobal = burkeResolution(M, 2, Check => true)
assert(Fglobal.dd^2 == 0)
assert all(length Fglobal - 1, i -> HH_(i+1) Fglobal == 0)
assert(#golodRanks(M, 2) == 3)
Bglobal = golodBetti(M, 2)
assert(class Bglobal === BettiTally)
///

TEST ///
-- totalBetti includes degree zero
S = QQ[x,y,z]
R = S/ideal(x^2-y^3)
M = coker vars R
N = R^2
Z = R^0
torBetti := (M,i) -> numgens prune Tor_i(M, coker vars ring M)
assert(totalBetti(M,0) == torBetti(M,0))
assert(totalBetti(M,1) == torBetti(M,1))
assert(totalBetti(N,0) == 2)
assert(totalBetti(Z,0) == 0)
assert(totalBetti(Z,1) == 0)
///

TEST ///
-- the global construction supports translated inhomogeneous quotients
S = QQ[x,y]
R = S/ideal(x-1)
mR = aInfinity R
assert(ring(mR#"resolution") === S)
ok := try (totalBetti(R^1,0); false) else true
assert ok
///

TEST ///
-- inhomogeneous global resolutions over ZZ use the positive transport
S = ZZ[x]
R = S/ideal(x^2-x)
mR = aInfinity R
assert(mR#"positiveRegrading")
mG = aInfinity(mR,R^1)
assert(mG#"positiveRegrading")
F = burkeResolution(R^1,3,Check => true)
assert(F.dd^2 == 0)
assert all(length F - 1, i -> HH_(i+1) F == 0)
///

TEST ///
kk = ZZ/101
S = kk[x,y,z,u]
I = ideal(u^3, x*y^2, (x+y)*z^2, x^2*u+z*u^2, y^2*u+x*z*u, y^2*z+y*z^2) -- has the betti nums as in Roos
R = S/I
mR = aInfinity(R,Order => 2);
-- checking that limiting order worked
assert all(select(keys mR, k -> class k === List), l -> #l <= 2)
mR = aInfinity(R,Order => 3);
assert all(select(keys mR, k -> class k === List), l -> #l <= 3)
///

TEST ///
S = ZZ/101[a..d]
R = S/ideal"a3,b3,c3,d3"
mA = aInfinity R;
--tensorCommutativity(M,N): M**N --> N**M.
B = mA#"resolution"
--m{2,2} is skew-symmetric, mimicking A_1**A_1 -> A_2
assert (0==mA#{2,2}+mA#{2,2}*tensorCommutativity (B_2,B_2)) -- anti-commutative
assert (0==mA#{3,3}-mA#{3,3}*tensorCommutativity (B_3,B_3)) -- commutative
assert (0==mA#{3,2}+mA#{2,3}*tensorCommutativity (B_3,B_2)) -- mixed shifted degrees are skew-compatible
///


TEST ///
debug needsPackage"AInfinity"
S = ZZ/101[a,b,c]
K = complex koszul vars S
KK = labeledTensorComplex{K,K}
assert(indices KK_5 == {{3, 2}, {2, 3}})
R = S/ideal a
KKl = labeledTensorComplex(R,KK)
assert(indices KKl_1 =={0, 1})
///

TEST ///
debug needsPackage "AInfinity"
S = ZZ/101[a,b,c]
R = S/ideal"a3,b3,c3"
M = coker vars R
n = 3
BB = burkeData(M,n)
assert(BB_2 == S^{3:-2}++S^{3:-3})
assert (indices BB_2 == {{2}, {2, 0}})
assert (source (BB_2_[{2,0}]) == S^{3:-3})
///

TEST ///
debug needsPackage "AInfinity"
S = ZZ/101[a,b]
X = labeler(A,S^1)
Y = labeler(B,S^2)
C = directSumWithLabels {X,Y}
assert(componentsAndIndices C == ({S^1 , S^2 }, {A, B}))
assert(C^[A] == map(S^1,S^3,{{1,0,0}}))
assert(label components C == {A,B})
assert(indices C == {A,B})
///

TEST ///
debug needsPackage"AInfinity"
S = ZZ/101[a,b,c]
K' = complex koszul vars S

K = labeledTensorComplex K' -- exercise the single-complex overload
assert(label K_2 == {2})
assert(K_0_[{0}] == map(S^1,S^1,id_(S^1)))
K1 = labeledTensorComplex(K',LengthLimit => 1)
assert(max K1 == 1)

K2 = labeledTensorComplex({K',K'}, LengthLimit => 3)
assert(K2_1_[{1,0}] == map(S^{6:-1},S^{3:-1},id_(S^{3:-1})||0*id_(S^{3:-1})))
assert(max K2 == 3)
-- LengthLimit bounds the total degree for any number of factors.
K3 = labeledTensorComplex({K',K',K'}, LengthLimit => 4)
assert(max K3 == 4)
assert(indices K3_4 == indices (labeledTensorComplex{K',K',K'})_4)

R = S/ideal a
RK = labeledTensorComplex(R,K)
assert(label RK_2 == {2})
assert(RK_0_[{0}] == map(R^1,R^1,1))
///

TEST ///

kk = ZZ/101
S = kk[x,y,z]
I = ideal"x2,y2,z2"*(ideal vars S)
R =S/I
mA = aInfinity R
mG = aInfinity(mA,coker vars R)
F = burkeResolution(coker vars R,6)
assert (F.dd^2==0)
assert all(5, i-> prune HH_(i+1)F == 0)
///


TEST ///
--a long resolution with more vars, pd M small
S = ZZ/101[x_1..x_4]
I = x_1*ideal(vars S)
R = S/I
M = R^1/ideal(x_1..x_2)
F = burkeResolution(M, 8, Check =>false)
assert(F.dd^2 == 0)
assert all(length F - 1, i-> prune HH_(i+1)F == 0)
///

TEST ///
-- Opposite A-infinity algebra: operation cutoff and involutive signs.
S = QQ[a,b,c]
R = S/(ideal(a)*ideal(a,b,c))
mR = aInfinity R
mRop = oppositeAInfinityAlgebra(mR,LengthLimit=>4)
assert(sort select(keys mRop,k -> class k === List)
    == {{2},{2,2},{3},{4}})
assert(mRop#"lengthLimit" == 4)
doubleOpposite = oppositeAInfinityAlgebra(mRop,LengthLimit=>4)
retainedKeys = sort select(keys mRop,k -> class k === List)
assert all(retainedKeys,k -> mR#k == doubleOpposite#k)
differentialsOnly = oppositeAInfinityAlgebra(mR,LengthLimit=>0)
assert(sort select(keys differentialsOnly,k -> class k === List)
    == {{2},{3},{4}})
///

TEST ///
-- Raw and packaged dual module structures, including LengthLimit.
S = QQ[x,y,z]
R = S/ideal(x^2)
mR = aInfinity R
M = coker vars R
mM = aInfinity(mR,M)
fullDual = dualAInfinityModule(mR,mM)
rawDual = dualAInfinityModule(mR,mM,LengthLimit=>3)
packagedDual = dualAInfinityStructure(mR,mM,LengthLimit=>3)
expectedKeys = {{1},{2},{2,0},{2,1},{3}}
assert(sort select(keys rawDual,k -> class k === List) == expectedKeys)
assert(sort select(keys packagedDual,k -> class k === List) == expectedKeys)
assert all(expectedKeys,k -> rawDual#k == fullDual#k)
assert(rawDual#"lengthLimit" == 3)
assert((packagedDual#"algebra")#"lengthLimit" == 3)
A = mM#"resolution"
H = packagedDual#"resolution"
p = length A
assert((min H,max H) == (0,p))
assert(H.dd^2 == 0)
assert(packagedDual#"normalizationShift" == dim S-p)
assert all(toList(0..p),j -> numgens H_j == numgens A_(p-j))

-- The truncated data assemble to a complex after base change to R.
diffsS = mapComponents(packagedDual#"algebra",packagedDual,3)/sum
diffsR = apply(diffsS,d -> map(R ** target d,R ** source d,substitute(matrix d,R)))
assert((complex diffsR).dd^2 == 0)
///

TEST ///
-- One-input dualization agrees with explicitly dualizing the regular module.
S = QQ[a,b,c]
R = S/(ideal(a)*ideal(a,b,c))
mR = aInfinity R
mRegular = aInfinity(mR,R^1)
explicitDual = dualAInfinityStructure(mR,mRegular,LengthLimit=>4)
implicitDual = dualAInfinityStructure(mR,LengthLimit=>4)
dualKeys = sort select(keys explicitDual,k -> class k === List)
assert(dualKeys == sort select(keys implicitDual,k -> class k === List))
assert all(dualKeys,k -> explicitDual#k == implicitDual#k)
assert(explicitDual#"resolution" == implicitDual#"resolution")
///

TEST ///
-- Requested dual degree, rather than the same source cutoff, determines
-- which source module operations are required.
S = QQ[x,y,z]
R = S/ideal(x^2)
mR = aInfinity R
M = coker vars R
mM = aInfinity(mR,M)
missingHighSource = hashTable apply(
    select(keys mM,k -> k =!= {2,0}),
    k -> k => mM#k)
assert(try (dualAInfinityStructure(mR,missingHighSource); false) else true)
lowDual = dualAInfinityStructure(mR,missingHighSource,LengthLimit=>3)
assert(not lowDual#?{2,2})
missingLowSource = hashTable apply(
    select(keys mM,k -> k =!= {2,2}),
    k -> k => mM#k)
assert(try (
    dualAInfinityStructure(mR,missingLowSource,LengthLimit=>3);
    false
    ) else true)
assert(try (oppositeAInfinityAlgebra(mR,LengthLimit=>-1); false) else true)
assert(try (dualAInfinityModule(mR,mM,LengthLimit=>1/2); false) else true)
///

TEST ///
-- Exercise the public dualizing-complex modes.  A polynomial ring gives one
-- normalized term; a hypersurface is Cohen--Macaulay, so its bounded model
-- has exactly one nonzero homology module.
S = QQ[x,y,z]
G = dualizingComplexViaAInfinity S
assert((min G,max G) == (3,3))
assert(G.dd^2 == 0)
R = S/ideal(x^2)
D = dualizingComplexViaAInfinity R
assert((min D,max D) == (2,3))
assert(D.dd^2 == 0)
assert(prune HH_2 D != 0)
assert(prune HH_3 D == 0)
-- Free mode deliberately returns a prefix, not a bounded dualizing complex.
F = dualizingComplexViaAInfinity(
    R,
    Bounded=>false,
    LengthLimit=>6)
assert((min F,max F) == (2,6))
assert(F.dd^2 == 0)
assert all(toList(2..6),i -> isFreeModule F_i)
-- Ideal input delegates to the quotient-ring method.
DI = dualizingComplexViaAInfinity ideal(x^2)
assert(DI.dd^2 == 0)
-- These switches skip lift and d^2 verification but not construction.
Funchecked = dualizingComplexViaAInfinity(
    R,
    Bounded=>false,
    LengthLimit=>4,
    Check=>false,
    VerifyComplex=>false)
assert((min Funchecked,max Funchecked) == (2,4))
-- Free mode requires a final degree; bounded mode does not accept one.
assert(try (dualizingComplexViaAInfinity(R,Bounded=>false); false) else true)
assert(try (
    dualizingComplexViaAInfinity(R,LengthLimit=>4);
    false
    ) else true)
-- A free prefix cannot end before its first normalized degree.
assert(try (
    dualizingComplexViaAInfinity(
        R,
        Bounded=>false,
        LengthLimit=>1);
    false
    ) else true)
///

TEST ///
-- Mathematical test: the Stanley--Reisner union of a plane and a line.
-- From 0 -> R -> S/(x) ++ S/(y,z) -> k -> 0, the Ext sequence gives
-- HH_1(D) = R/(y,z) and HH_2(D) = R/(x), up to internal shifts.
S = QQ[x,y,z]
P = ideal x
Q = ideal(y,z)
R = S/intersect(P,Q)
assert(dim R == 2)
assert(dim S-pdim(coker presentation R) == 1)
D = dualizingComplexViaAInfinity R
assert(D.dd^2 == 0)
assert(select(toList(min D..max D),i -> prune HH_i D != 0) == {1,2})
H1 = prune HH_1 D
H2 = prune HH_2 D
assert((dim H1,dim H2) == (1,2))
assert isIsomorphic(H1,R^1/substitute(Q,R))
assert isIsomorphic(H2,R^1/substitute(P,R))
///

TEST ///
-- Mathematical test: two disjoint edges form a pure, disconnected
-- Stanley--Reisner complex.  Mayer--Vietoris gives a residue-field
-- deficiency module in degree 1 and the two facet rings in degree 2.
S = QQ[a,b,c,d]
P = ideal(a,b)
Q = ideal(c,d)
R = S/intersect(P,Q)
assert(dim R == 2)
assert(dim S-pdim(coker presentation R) == 1)
D = dualizingComplexViaAInfinity R
assert(D.dd^2 == 0)
assert(select(toList(min D..max D),i -> prune HH_i D != 0) == {1,2})
H1 = prune HH_1 D
H2 = prune HH_2 D
expectedH2 = (R^1/substitute(P,R)) ++ (R^1/substitute(Q,R))
assert((dim H1,dim H2) == (0,2))
assert isIsomorphic(H1,coker vars R)
assert isIsomorphic(H2,expectedH2)
///

TEST ///
-- Mathematical non-homogeneous test: a plane joined to the affine elliptic
-- curve y=0, z^2=x^3+x+1.  They meet in two points.  The elliptic component
-- rules out a positive cone structure; in these coordinates x*f also has x
-- as its unique lowest positive-weight term, while x is not in the ideal.
-- Mayer--Vietoris predicts curve-supported HH_1 and plane-supported HH_2.
S = QQ[x,y,z]
f = z^2-x^3-x-1
P = ideal x
Q = ideal(y,f)
I = intersect(P,Q)
R = S/I
assert(not isHomogeneous R)
assert(not isSubset(P,I))
assert((dim(S/(P+Q)),degree(S/(P+Q))) == (0,2))
assert(sort apply(minimalPrimes I,J -> dim(S/J)) == {1,2})
assert(dim R == 2)
assert(dim S-pdim(coker presentation R) == 1)
D = dualizingComplexViaAInfinity R
assert(D.dd^2 == 0)
assert(select(toList(min D..max D),i -> prune HH_i D != 0) == {1,2})
H1 = prune HH_1 D
H2 = prune HH_2 D
assert((dim H1,dim H2) == (1,2))
-- These homologies are cyclic with precisely the expected component support.
assert(numgens H1 == 1 and trim ann H1 == trim substitute(Q,R))
assert(numgens H2 == 1 and trim ann H2 == trim substitute(P,R))
///

TEST ///
-- The opposite algebra and the dual module satisfy the A-infinity identities
-- over S, including the epsilon terms that vanish after base change to R.
-- For this ring the dual module is not a module over the original algebra.
debug needsPackage "AInfinity"
strip = f -> map((ring f)^(numrows f),(ring f)^(numcols f),entries f)
kron = L -> fold(L,(a,b) -> a ** b)
idr = (S,r) -> id_(S^r)
residual = (mR,m,k,isModule) -> (
    B := mR#"resolution"; G := m#"resolution"; S := ring B;
    rk := (C,j) -> if j >= min C and j <= max C then numgens C_j else 0;
    r := j -> rk(B,j);
    wr := w -> if isModule then product(apply(drop(w,-1),r))*rk(G,last w) else product apply(w,r);
    tgt := if isModule then rk(G,sum k-2) else r(sum k-2);
    opM := (h,w,t) -> if h#?w then strip matrix h#w else map(S^t,S^(wr w),0);
    n := #k;
    comps := if isModule then mapComponents k else algebraMapComponents k;
    total := sum(comps, v -> (
        (sgn,p,q,w) := toSequence v;
        k2 := k_{p..q};
        pre := idr(S,product apply(k_{0..p-1},r));
        inner := if isModule and q == n-1 then kron{pre,opM(m,k2,rk(G,sum k2-1))}
            else if isModule then kron{pre,opM(mR,k2,r(sum k2-1)),
                idr(S,product apply(k_{q+1..n-2},r)),idr(S,rk(G,last k))}
            else kron{pre,opM(mR,k2,r(sum k2-1)),idr(S,product apply(k_{q+1..n-1},r))};
        sgn * opM(if isModule then m else mR,w,tgt) * inner));
    e := strip matrix (mR#"SResolution").dd_1;
    eps := if n != 2 then 0
        else if isModule then (if k_0 == 2 then e ** idr(S,rk(G,k_1)) else 0)
        else (if k_0 == 2 then e ** idr(S,r k_1) else 0)
            - (if k_1 == 2 then idr(S,r k_0) ** e else 0);
    total - eps == 0)
algebraOK = mR -> (B := mR#"resolution";
    all(select(bWords(max B,max B+2),w -> #w >= 2),k -> residual(mR,mR,k,false)))
moduleOK = (mR,m) -> (B := mR#"resolution"; G := m#"resolution";
    all(flatten for g from min G to max G list
        apply(bWords(max B,max G+2-g),w -> append(w,g)),k -> residual(mR,m,k,true)))
S = ZZ/101[x,y,z]
R = S/(ideal vars S)^2
mR = aInfinity R
assert algebraOK mR
for M in {R^1,coker vars R} do (
    mM := aInfinity(mR,M);
    assert moduleOK(mR,mM);
    mH := dualAInfinityStructure(mR,mM);
    assert algebraOK mH#"algebra";
    assert moduleOK(mH#"algebra",mH));
assert not moduleOK(mR,dualAInfinityStructure mR)
///

TEST ///
-- For a tower R = (S/I)/J the normalization uses S, not ambient R = S/I.
S = QQ[x,y,z]
T = S/ideal(x^2)
R = T/ideal(y^2)
use S
R' = S/ideal(x^2,y^2)
D = dualizingComplexViaAInfinity R
D' = dualizingComplexViaAInfinity R'
assert((min D,max D) == (min D',max D'))
assert((dualAInfinityStructure aInfinity R)#"normalizationShift" == 1)
assert(prune HH_1 D != 0 and prune HH_2 D == 0)
///

TEST ///
-- A truncated algebra does not depend on earlier cached computations, and
-- is rejected where the complete structure is required.
S = ZZ/101[a..e]
I = ideal(a^2,b^2,c^2,d^2,e^2,a*b*c,c*d*e)
R1 = S/I
R2 = S/I
fresh = aInfinity(R1, LengthLimit => 6)
full = aInfinity R2
afterFull = aInfinity(R2, LengthLimit => 6)
listKeys = h -> sort select(keys h, k -> class k === List)
assert(listKeys fresh == listKeys afterFull)
assert all(listKeys fresh, k -> sum k <= 6)
assert(fresh#"lengthLimit" == 6 and full#"lengthLimit" == 1 + max full#"resolution")
assert(try (dualAInfinityStructure afterFull; false) else true)
assert((oppositeAInfinityAlgebra(fresh, LengthLimit => 10))#"lengthLimit" == 6)
-- A module structure cannot be built over a too-short algebra.
assert(try (aInfinity(aInfinity(R1, LengthLimit => 3), R1^1); false) else true)
-- A module truncated at the same limit only needs the truncated algebra.
M = coker vars R1
mM = aInfinity(aInfinity(R1, LengthLimit => 4), M, LengthLimit => 4)
assert all(listKeys mM, k -> #k == 1 or sum k <= 4)
///

TEST ///
-- Origin-local predicates require the defining ideal to vanish at the origin.
S = QQ[x]
R = S/ideal(x-1)
C = complex {map(R^1,R^1,{{x}})}
assert(try (isLocallyMinimal C; false) else true)
assert(try (isLocallyAcyclic C; false) else true)
-- Quotient by the zero ideal: a single normalized term.
S = QQ[u,v]
D = dualizingComplexViaAInfinity(S/ideal(0_S))
assert((min D,max D) == (2,2))
F = dualizingComplexViaAInfinity(S/ideal(0_S),Bounded => false,LengthLimit => 4)
assert(F.dd^2 == 0)
///

-- Tests written before changing the implementation, from documented contracts
-- and independent mathematical expectations. Appended before end in the copy.

TEST ///
-- Degree zero includes the complete graded zeroth column, with its shifts.
S = QQ[x,y]
R = S/ideal(x^2,y^2)
assert(golodBetti(coker vars R,0) == betti complex {S^1})
assert(golodBetti(R^2,0) == betti complex {S^2})
assert(golodBetti(R^{-2},0) == betti complex {S^{-2}})
assert(golodBetti((coker vars R)**R^{-3},0) == betti complex {S^{-3}})
assert(golodBetti(R^0,0) == betti complex {S^0})
///

TEST ///
-- Inhomogeneous and zero-weight paths use auxiliary internal degrees.
S = QQ[u,v]
R = S/ideal(u^2-v^3)
assert(golodBetti(coker vars R,0) == betti complex {S^1})
assert(golodBetti(R^2,0) == betti complex {S^2})
assert(golodBetti(R^0,0) == betti complex {S^0})
S = QQ[a,b,Degrees=>{0,1}]
R = S/ideal(a^2)
assert(golodBetti(coker vars R,0) == betti complex {S^1})
///

TEST ///
-- Padded free resolutions have zero terms; their displays must remain usable.
S = QQ[x,y]
R = S/ideal(0_S)
F = burkeResolution(coker vars R,4,Check=>true)
assert(apply(5,i->rank F_i) == {1,2,1,0,0})
assert instance(picture F,Net)
assert instance(picture F.dd_3,Net)
assert instance(picture F_3,Net)
assert instance(displayBlocks F.dd_3,Net)
assert instance(displayBlocks F.dd_4,Net)
assert(toString picture F.dd_2 =!= toString picture(F.dd_2,ShowRanks=>true))
///

TEST ///
-- Every term may be zero, including over a ring with no variables.
S = QQ[]
R = S/ideal(0_S)
F = burkeResolution(R^0,2,Check=>true)
assert(F.dd^2 == 0)
assert instance(picture F,Net)
assert instance(picture F_0,Net)
assert instance(displayBlocks F.dd_1,Net)
assert(apply(4,i->totalBetti(R^0,i)) == {0,0,0,0})
///

TEST ///
-- A hand-specified labeled matrix gives independent block-selection oracles.
S = QQ[x,y]
src = directSum {{2}=>S^1,{2,0}=>S^2}
tar = directSum {{1}=>S^1,{3}=>S^1}
assert(indices src == {{2},{2,0}})
assert(indices tar == {{1},{3}})
f = map(tar,src,matrix{{1,x,y},{0,1,x}})
assert(entries extractBlocks(f,{2}) == {{1_S},{0_S}})
assert(entries extractBlocks(f,{{2,0},{2}}) == {{x,y,1_S},{1_S,x,0_S}})
assert(entries extractBlocks(f,{3},{2,0}) == {{1_S,x}})
assert(entries extractBlocks(f,{{3},{1}},{2}) == {{0_S},{1_S}})
assert instance(picture f,Net)
assert instance(displayBlocks f,Net)
assert(toString picture f =!= toString picture(f,ShowRanks=>true))
///

TEST ///
-- Check the public assembly interfaces, including the zeroth incoming map.
S = QQ[x,y]
R = S/ideal(x^2)
M = coker vars R
mR = aInfinity R
mM = aInfinity(mR,M)
F = burkeResolution(M,4)
for i from 1 to 3 do (
    pieces := adjacentBurkeComponents(mR,mM,i);
    assert(pieces == mapComponents1(mR,mM,i));
    assert(sum(pieces#0) == burkeDifferential(mR,mM,i));
    assert(sum(pieces#1) == burkeDifferential(mR,mM,i+1));
    d := burkeDifferential(mR,mM,i);
    assert(entries substitute(matrix d,R) == entries F.dd_i);
    assert(ring d === S));
z = adjacentBurkeComponents(mR,mM,0)
assert(#(z#0) == 1)
assert(numrows(first(z#0)) == 0 and numcols(first(z#0)) == rank F_0)
assert(mapComponents({0}) == {})
assert(mapComponents(mR,mM,0) == {})
///

TEST ///
-- Known Golod and non-Golod rings; a Boolean type check is insufficient.
for kk in {QQ,ZZ/2} do (
    S := kk[x,y,z];
    assert isGolodAInf(S/ideal(x^3));
    assert isGolodAInf((ideal vars S)^2);
    assert not isGolodAInf(S/ideal(x^2,y^2));
    assert(hasMinimalMult(S/ideal(x^2,y^2),1));
    assert not hasMinimalMult(S/ideal(x^2,y^2),2));
S = (ZZ/101)[x,y,z,u]
I = ideal(u^3,x*y^2,(x+y)*z^2,x^2*u+z*u^2,y^2*u+x*z*u,y^2*z+y*z^2)
J = trim(I+(ideal vars S)^6)
assert hasMinimalMult(J,2)
assert not isGolodAInf J
///

TEST ///
-- Exactness and minimality predicates need successful true AND false cases.
S = QQ[x,y]
K = complex koszul vars S
assert isLocallyAcyclic K
assert isLocallyMinimal K
C = complex {map(S^1,S^1,0),map(S^1,S^1,0)}
assert not isLocallyAcyclic C
C = complex {map(S^1,S^1,{{x}}),map(S^1,S^1,{{y}})}
assert not isLocallyAcyclic C
C = complex {id_(S^1)}
assert not isLocallyMinimal C
assert isLocallyAcyclic C
///

TEST ///
-- Independent rational-series oracles, without asking the implementation
-- to recompute its own expected answer.
S = QQ[x,y,z]
R = S/(ideal vars S)^2
assert(golodRanks(coker vars R,32) == apply(33,i->3^i))
S = QQ[x,y]
R = S/ideal(x^2,y^2)
assert(golodRanks(coker vars R,6) == {1,2,3,5,8,13,21})
assert(apply(7,i->totalBetti(coker vars R,i)) == {1,2,3,4,5,6,7})
R = S/ideal(0_S)
assert(golodRanks(coker vars R,8) == {1,2,1,0,0,0,0,0,0})
assert(golodRanks(R^0,8) == toList(9:0))
S = QQ[u,v]
R = S/ideal(u^2-v^3)
assert(golodRanks(coker vars R,8) == {1,2,2,2,2,2,2,2,2})
///

TEST ///
-- Mixed ranks and twists exercise adjoints beyond the residue-field fixture.
for kk in {QQ,ZZ/2} do (
    S := kk[x,y,z]; R := S/ideal(x^2,y^2);
    M := R^1 ++ ((coker vars R)**R^{-2});
    mR := aInfinity R; mM := aInfinity(mR,M);
    op := oppositeAInfinityAlgebra oppositeAInfinityAlgebra mR;
    ks := select(keys mR,k->class k === List);
    assert all(ks,k->op#k == mR#k);
    h := dualAInfinityStructure(mR,mM);
    h2 := dualAInfinityStructure(h#"algebra",h);
    assert(h2#"resolution" == mM#"resolution");
    assert all(select(keys mM,k->class k === List),k->h2#k == mM#k);
    h0 := dualAInfinityStructure(mR,mM,LengthLimit=>0);
    assert all(select(keys h0,k->class k === List),k->#k == 1);
    assert(h0#"resolution" == h#"resolution"));
///

TEST ///
-- Independent Ext oracle for a non-Cohen--Macaulay ring with two supports.
S = QQ[x,y,z]
R = S/(x*ideal(x,y,z))
D = dualizingComplexViaAInfinity R
assert(D.dd^2 == 0)
assert(select(toList(min D..max D),i->prune HH_i D != 0) == {0,2})
assert isIsomorphic(prune HH_0 D,coker vars R)
assert isIsomorphic(prune HH_2 D,R^1/ideal(R_0))
for i from min D to max D do (
    H := prune pushForward(map(R,S),HH_i D);
    E := prune Ext^(dim S-i)(coker presentation R,S^1);
    assert((H == 0 and E == 0) or isIsomorphic(H,E)));
///

TEST ///
-- Prefix endpoints and the distinction between bounded and free models.
S = QQ[x,y,z]
R = S/ideal(x^2)
F = dualizingComplexViaAInfinity(R,Bounded=>false,LengthLimit=>2)
assert((min F,max F) == (2,2))
assert isFreeModule F_2
F = dualizingComplexViaAInfinity(R,Bounded=>false,LengthLimit=>4)
assert((min F,max F) == (2,4))
assert(F.dd^2 == 0)
assert all(toList(2..4),i->isFreeModule F_i)
D = dualizingComplexViaAInfinity R
assert(prune HH_2 D != 0 and prune HH_3 D == 0)
assert(D == dualizingComplexViaAInfinity(R,Check=>false,VerifyComplex=>false))
///

TEST ///
-- The interior-degree convention is invariant under shifts.
S = QQ[x]
for b in {-3,-1,0,2} do (
    C := complex({map(S^1,S^1,0),map(S^1,S^1,0)},Base=>b);
    assert not isLocallyAcyclic C;
    E := complex({id_(S^1),map(S^1,S^0,0)},Base=>b);
    assert isLocallyAcyclic E);
///

TEST ///
-- Earlier review fixes: Ideal/infinity dispatch and oversized algebra limits.
S = QQ[x,y]
I = ideal(x^2,y^2)
assert(hasMinimalMult(I,infinity) == hasMinimalMult(S/I,infinity))
assert not hasMinimalMult(I,infinity)
assert hasMinimalMult(ideal(x^3),infinity)
R = S/I
full = aInfinity R
large = aInfinity(R,LengthLimit=>100,Check=>true)
ks = sort select(keys full,k->class k === List)
assert(ks == sort select(keys large,k->class k === List))
assert all(ks,k->full#k == large#k)
assert(large#"lengthLimit" == full#"lengthLimit")
///

TEST ///
-- Distinguish an intrinsic test from the bound for the input presentation.
S=QQ[x,y,z]
I=ideal(S_0-S_1^2,S_1-S_2^2)
assert isGolodAInf I
assert(try(hasMinimalMult I;false) else true)
assert isGolodAInf(I+ideal(S_2^3))
T=QQ[u,v,w]
J=ideal(T_0-T_1^2,T_1^2,T_2^2)
assert not isGolodAInf J
///

TEST ///
-- Rational points can be supplied in either the quotient or its ambient.
-- A selected-model computation elsewhere must not change this result.
S=QQ[x,y]
P=ideal(S_0-1,S_1+2)
I=ideal((S_0-1)^2,(S_1+2)^2)
R=S/I
assert not isGolodAInf(R,P)
assert not isGolodAInf(R,substitute(P,R))
assert not isGolodAInf(I,P)
assert(try (isGolodAInf R;false) else true)
assert(try (isGolodAInf(R,ideal vars S);false) else true)
assert(try (isGolodAInf(R,ideal(1_R));false) else true)
assert(try (isGolodAInf(S,ideal S_0);false) else true)
assert(try (isGolodAInf(S,ideal(S_0^2+1,S_1));false) else true)
T=QQ[a]
assert(try (isGolodAInf(R,ideal T_0);false) else true)
///

TEST ///
-- No global polynomial substitution can split this product into one field.
-- At either rational point the local ring is a field.
S=QQ[x]
I=ideal(S_0*(S_0-1))
R=S/I
assert isGolodAInf R
assert isGolodAInf(R,ideal(S_0-1))
assert isGolodAInf(R,ideal(R_0-1))
assert(try (isGolodAInf(R,ideal(S_0-2));false) else true)
-- The same argument is valid over a finite field.
T=ZZ/5[a,b]
assert not isGolodAInf(T/ideal((T_0-2)^2,(T_1+1)^2),ideal(T_0-2,T_1+1))
///

TEST ///
-- Two independent nonlinear local equations prevent polynomial elimination.
-- They become regular parameters after completion. Both answers occur.
S=QQ[x,y,z]
f=S_0+S_0^2
assert isGolodAInf(S/ideal(f,S_1^2))
assert not isGolodAInf(S/ideal(f,S_1^2,S_2^2))
assert isGolodAInf(S/(ideal f+(ideal(S_1,S_2))^2))
T=QQ[a,b,c,d]
L=ideal(T_0+T_0^2,T_1+T_1^2)
assert not isGolodAInf(T/(L+ideal(T_2^2,T_3^2)))
assert isGolodAInf(T/(L+(ideal(T_2,T_3))^2))
///

TEST ///
-- A disjoint closed component can make the GLOBAL free S-resolution
-- nonminimal at the origin, even for an ideal contained in the square.
S=QQ[x,y]
D=ideal(1-S_0,S_1)
H=S/(ideal(S_0^2)*D)
C=S/(ideal(S_0^2,S_1^2)*D)
assert not isLocallyMinimal((aInfinity H)#"SResolution")
assert not isLocallyMinimal((aInfinity C)#"SResolution")
assert isGolodAInf H
assert not isGolodAInf C
assert(try (hasMinimalMult(C,2);false) else true)
T=QQ[]
assert isGolodAInf T
assert isGolodAInf(T,ideal vars T)
///

load "./AInfinity/typed-tests.m2"
load "./AInfinity/dg-tests.m2"
load "./AInfinity/dg-module-tests.m2"
load "./AInfinity/operation-tests.m2"
load "./AInfinity/dg-precision-tests.m2"
load "./AInfinity/equivalence-tests.m2"
load "./AInfinity/transfer-tests.m2"
load "./AInfinity/module-transfer-tests.m2"
load "./AInfinity/joint-taylor-tests.m2"
load "./AInfinity/joint-cutoff-tests.m2"
load "./AInfinity/joint-precision-tests.m2"
load "./AInfinity/joint-source-tests.m2"
load "./AInfinity/module-check-tests.m2"
load "./AInfinity/scalar-tests.m2"
load "./AInfinity/contract-tests.m2"
if DGAlgebras.Dictionary#?"taylorComplexDGA" then load "./AInfinity/taylor-tests.m2"
load "./AInfinity/regressions.m2"
load "./AInfinity/merged-tests.m2"

end
