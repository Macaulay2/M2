export {
    -- Types
    "SheafMap",
    -- Methods
--  "yonedaSheafExtension",
--  "yonedaSheafExtension'",
--  "cotangentSurjection",
--  "eulerSequence",
--  "idealSheafSequence",
--  "embeddedToAbstract",
--  "ExtLongExactSequence",
    }

-----------------------------------------------------------------------------
-- Local utilities
-----------------------------------------------------------------------------

-- given a graded map, truncate only the source
-- and return the inclusion composed with the map
subtruncate = { MinimalGenerators => false } >> opts -> (degs, f) -> truncate(, degs, f, opts)

-----------------------------------------------------------------------------
-- SheafHom type declarations and basic constructors
-----------------------------------------------------------------------------

SheafMap = new Type of HashTable
SheafMap.synonym = "morphism of sheaves"

-- Temporarily moved here
importFrom_Core { "isMorphism", "isAbelianCategory", "raw" }
isMorphism SheafMap := isAbelianCategory CoherentSheaf := x -> true

-- A cutoff below all generators leaves the original presentation intact.
sheafMapMinDegree = (cacheValue symbol sheafMapMinDegree) (M -> min flatten degrees M)
sheafMapSource = (d, M) -> (
    if d <= sheafMapMinDegree M then return M;
    -- Keep the most recent proper truncation, which consecutive maps often share.
    if M.cache#?(symbol sheafMapSource) then (
        previous := M.cache#(symbol sheafMapSource);
        if first previous === d then return last previous);
    D := truncate(d, M, MinimalGenerators => false);
    M.cache#(symbol sheafMapSource) = (d, D);
    D)

-- Different presentations may represent the same truncation in a common ambient module.
representsSheafMapSource = (D, d, N) -> (
    E := sheafMapSource(d, N);
    D == E or (try isIsomorphism inducedMap(E, D) else false))

zeroSheafMapSource = M -> M == 0 or (if isField coefficientRing ring M then dim M <= 0
    else vertexDegreeBound M < infinity)

-- Matrices with nonfree sources need not respect the relations of their source.
respectsSheafMapRelations = (cacheValue symbol respectsSheafMapRelations) isWellDefined
isSheafMapMatrix = phi -> isHomogeneous phi and (isFreeModule source phi or respectsSheafMapRelations phi)

protect lastSheafMap
protect fullSheafMapRepresentative
-- TODO: if over affine variety, dehomogenize the maps
map(CoherentSheaf, CoherentSheaf, Matrix) := SheafMap => opts -> (G, F, phi) -> (
    -- Keep only the most recent construction per source sheaf.
    supplied := phi;
    if F.cache#?(symbol lastSheafMap) then (
        previous := F.cache#(symbol lastSheafMap);
        if previous#0 === phi and previous#1 === opts.Degree and (previous#2).source === F and (previous#2).target === G
        then return previous#2);
    if variety G =!= variety F then error "expected sheaves over the same variety";
    if not instance(variety F, ProjectiveVariety) then error "maps of sheaves not yet implemented on other varieties";
    if ring phi =!= ring variety F then error "expected matrix and sheaves over the same ring";
    if not isSheafMapMatrix phi then error "expected a well-defined homogeneous matrix";
    M := module F;
    N := source phi;
    deg := if opts.Degree === null or opts.Degree === -infinity then sheafMapMinDegree N else opts.Degree;
    if not instance(deg, ZZ) and deg =!= infinity then error "expected an integer truncation degree";
    if deg === infinity and not (zeroSheafMapSource M and (N === M or zeroSheafMapSource N))
    then error "infinite truncation requires a zero source sheaf";
    D := sheafMapSource(deg, M);
    if D =!= N then (
        if M =!= N and not representsSheafMapSource(D, deg, N)
        then error "matrix source does not represent the prescribed truncation";
        phi = if D == 0 then map(target phi, D, 0, Degree => degree phi)
            else phi * inducedMap(N, D));
    if module G =!= target phi then (
        phi = if source phi == 0 or target phi == 0 then map(module G, source phi, 0, Degree => degree phi)
            else if ambient(module G) === ambient(target phi)
            then inducedMap(module G, source phi, phi, Degree => degree phi)
            else error "matrix target and declared target have different ambient modules");
    f := new SheafMap from {
	symbol variety => variety F,
        symbol source => F,
        symbol target => G,
        symbol degree => deg,
        symbol map => phi,
        symbol cache => new CacheTable
        };
    -- A supplied map on the whole source can be much smaller than its tail.
    if N === M and target supplied === module G and numcols supplied < numcols phi
    then f.cache#(symbol fullSheafMapRepresentative, f) = supplied;
    F.cache#(symbol lastSheafMap) = (supplied, opts.Degree, f);
    f)

map(CoherentSheaf, Nothing, Matrix) := SheafMap => opts -> (F, null, psi) -> map(F, sheaf(variety F, source psi), psi, opts)
map(Nothing, CoherentSheaf, Matrix) := SheafMap => opts -> (null, G, psi) -> map(sheaf(variety G, target psi), G, psi, opts)

-- TODO: accept a list of lists instead of matrix

-- The positional degree is the truncation cutoff of the source.
map(CoherentSheaf, CoherentSheaf, Matrix, ZZ)             :=
map(CoherentSheaf, CoherentSheaf, Matrix, InfiniteNumber) := SheafMap => opts -> (G, F, phi, d) ->
    map(G, F, phi, opts ++ {Degree => d})

map(CoherentSheaf, CoherentSheaf, ZZ) := SheafMap => opts -> (G, F, n) -> (
    assertSameVariety(G, F);
    phi := if n === 0 then map(module G, module F, 0)
        else if F === G then n * id_(module F)
        else error "expected 0 or source and target equal";
    map(G, F, phi, opts))
map(CoherentSheaf, Module, ZZ) := SheafMap => opts -> (G, M, n) -> map(G, sheaf(variety G, M), n, opts)
map(Module, CoherentSheaf, ZZ) := SheafMap => opts -> (N, F, n) -> map(sheaf(variety F, N), F, n, opts)

map(CoherentSheaf, CoherentSheaf, SheafMap) := SheafMap => opts -> (G, F, f) -> (
    assertSameVariety(G, F, f);
    d := if opts.Degree === null then f.degree else opts.Degree;
    if G === target f and F === source f and d === f.degree then f
    else map(G, F, matrix f, opts ++ {Degree => d}))

sheaf SheafMap             := SheafMap =>  f          -> f
sheaf Matrix := Matrix^~   := SheafMap =>  phi        -> sheaf(variety ring phi, phi)
sheaf(Matrix, ZZ)          := SheafMap => (phi, d)    -> sheaf(variety ring phi, phi, d)
sheaf(Variety, Matrix)     := SheafMap => (X, phi)    -> map(sheaf_X target phi, sheaf_X source phi, phi)
sheaf(Variety, Matrix, ZZ) := SheafMap => (X, phi, d) -> map(sheaf_X target phi, sheaf_X source phi, phi, d)

random(CoherentSheaf, CoherentSheaf) := SheafMap => opts -> (G, F) -> (
    assertSameVariety(G, F);
    map(G, F, random(module G, module F, opts)))

-- Validate the stored domain independently of the constructor's truncation cache.
-- Keep one computed tail and one alternate presentation already checked against it.
validStoredSheafMapSource := (F, d, N) -> (
    M := module F;
    if d === infinity then return (N == 0 and zeroSheafMapSource M);
    previous := F.cache#(symbol validStoredSheafMapSource) ?? null;
    known := previous =!= null and previous#0 === M and previous#1 === d;
    if known and (N === previous#2 or N === previous#3) then return true;
    -- Construction can accept a fuller domain and restrict it. The stored
    -- domain itself must already represent the cutoff.
    D := if known then previous#2 else if d <= min flatten degrees M then M
        else truncate(d, M, MinimalGenerators => false);
    if N =!= D and N != D and not (N == 0 and D == 0) and
        not (try isIsomorphism inducedMap(N, D) else false) then return false;
    F.cache#(symbol validStoredSheafMapSource) = (M, d, D, N);
    true)

isWellDefined SheafMap := f -> try (
    assert'(set keys f === set {
            symbol variety, symbol source, symbol target,
            symbol degree, symbol map, symbol cache },
        "the hash table does not have the expected keys")
    and assert'(instance(f.variety, ProjectiveVariety) and
        instance(f.source, CoherentSheaf) and instance(f.target, CoherentSheaf) and
        instance(f.cache, CacheTable) and instance(f.map, Matrix) and
        (instance(f.degree, ZZ) or f.degree === infinity),
        "the hash table does not have the expected values")
    and isWellDefined f.source and (f.source === f.target or isWellDefined f.target)
    and assert'(f.variety === variety f.source and f.variety === variety f.target and
        ring f.map === ring f.variety,
        "underlying variety or ring does not match")
    and assert'(module f.target === target f.map, "matrix target does not match target sheaf")
    and (
        m := f.map;
        N := source m;
        a := raw m;
        assert'(instance(m.cache, CacheTable) and source a === raw cover N and
            target a === raw cover target m, "matrix does not match its free covers")
        -- Matrix copies may share a cache. Check the actual entries and source relations.
        and assert'(isHomogeneous a and isHomogeneous N and (isFreeModule N or isWellDefined m),
            "expected a well-defined homogeneous matrix")
        and assert'(validStoredSheafMapSource(f.source, f.degree, N),
            "matrix source does not match the declared truncation"))
    ) else assert'(false, "malformed sheaf map data")

-- basic methods
source  SheafMap := CoherentSheaf => f -> f.source
target  SheafMap := CoherentSheaf => f -> f.target
variety SheafMap := Variety       => f -> f.variety
ring    SheafMap := SheafOfRings  => f -> sheaf f.variety
matrix  SheafMap := Matrix   => o -> f -> f.map
degree  SheafMap := List          => f -> degree f.map
-- TODO: add a method that returns f.degree

image    SheafMap := CoherentSheaf =>         f -> sheaf(f.variety, image    matrix f)
kernel   SheafMap := CoherentSheaf => opts -> f -> sheaf(f.variety, kernel   matrix f)
coimage  SheafMap := CoherentSheaf =>         f -> sheaf(f.variety, coimage  matrix f)
cokernel SheafMap := CoherentSheaf =>         f -> sheaf(f.variety, cokernel matrix f)

isInjective  SheafMap := Boolean => f -> ker f == 0
isSurjective SheafMap := Boolean => f -> coker f == 0

-- TODO: is sheaf sufficient here, or should we specify source/target/degree?
cover   SheafMap := SheafMap => f -> sheaf(f.variety, cover   matrix f)
ambient SheafMap := SheafMap => f -> sheaf(f.variety, ambient matrix f)
super   SheafMap := SheafMap => f -> sheaf(f.variety, super   matrix f)

-- Equality in a fixed Hom group can be checked on any common source tail.
-- The difference vanishes on Proj when the irrelevant ideal kills its image to some power.
zeroSheafMatrix = m -> m == 0 or zeroSheafMapSource image m

parallelSheafMaps = (f, g) -> (variety f === variety g
    and (source f === source g or source f == source g)
    and (target f === target g or target f == target g))

alignParallelSheafMap = (f, g) -> (
    if source f =!= source g then g = g * id_(source f);
    if target f =!= target g then g = id_(target f) * g;
    g)

sameSheafMap = (f, g) -> (
    if not parallelSheafMaps(f, g) then return false;
    g = alignParallelSheafMap(f, g);
    if degree f =!= degree g then return zeroSheafMatrix matrix f and zeroSheafMatrix matrix g;
    if matrix f === matrix g then return true;
    d := commonSheafMapCutoff {f, g};
    a := sheafMatrixAtCutoff(d, f);
    b := sheafMatrixAtCutoff(d, g);
    a == b or zeroSheafMatrix(a - b))

-- Repeated comparisons of the same immutable maps need only one tail calculation.
-- Retain at most one comparison per map.
protect lastSheafComparison
SheafMap == SheafMap := Boolean => (f, g) -> f === g or (
    -- A change of coordinates can depend on externally supplied pruning hooks.
    if source f =!= source g or target f =!= target g then return sameSheafMap(f, g);
    if f.cache.?lastSheafComparison then (
        previous := f.cache.lastSheafComparison;
        if previous#0 === g then return previous#1);
    sameMap := sameSheafMap(f, g);
    f.cache.lastSheafComparison = (g, sameMap);
    sameMap)

SheafMap == ZZ := Boolean => (f, n) -> if n === 0 then zeroSheafMatrix matrix f else (
    (source f === target f or source f == target f) and f == n * id_(source f))
ZZ == SheafMap := Boolean => (n, f) -> f == n

isIsomorphism SheafMap := Boolean => f -> isInjective f and isSurjective f

-- TODO: isomorphisms of modules are cached under Y.cache.cache.Isomorphisms,
-- where Y is the youngest of the modules, but currently isomorphisms of sheaves
-- is simply cached under the source. We should fix this.
importFrom_Isomorphism "Isomorphisms"

isIsomorphic(CoherentSheaf, CoherentSheaf) := Boolean => o -> (F, G) -> (
    if F === G then return true;
    if variety F =!= variety G then return false;
    if G.cache.?Isomorphisms and G.cache.Isomorphisms#?F then return true;
    -- Keep track of which presentations the module isomorphism identifies.
    key := symbol minimalPresentation => options prune;
    isoCache := G.cache.Isomorphisms ??= new MutableHashTable;
    if F.cache#?key and G.cache#?key then (
        P := module(F.cache#key); Q := module(G.cache#key);
        if isIsomorphic(P, Q, o, Strict => true, Homogeneous => true) then (
            isoCache#F = (P, Q, null);
            return true));
    d := 1 + max(regularity module F, regularity module G);
    M := sheafMapSource(d, module F); N := sheafMapSource(d, module G);
    if not isIsomorphic(M, N, o, Strict => true, Homogeneous => true) then return false;
    isoCache#F = (M, N, d);
    true)

isomorphism(CoherentSheaf, CoherentSheaf) := SheafMap => o -> (F, G) -> (
    if F === G then return id_F;
    if not isIsomorphic(F, G, o) then error "could not find an isomorphism of the sheaves";
    (M, N, d) := G.cache.Isomorphisms#F;
    h := isomorphism(M, N, o, Strict => true, Homogeneous => true);
    if d =!= null then return map(F, G, inducedMap(module F, M) * h, d);
    P := prune F; Q := prune G;
    inverse pruningComparison(F, P) * map(P, Q, h) * pruningComparison(G, Q))

isIsomorphic(SheafMap, SheafMap) := Boolean => o -> (psi, phi) -> isIsomorphic(coker phi, coker psi, o)

-- arithmetic ops
- SheafMap := f -> map(target f, source f, -matrix f, f.degree)
ZZ * SheafMap := RingElement * SheafMap := (r, f) -> map(target f, source f, r * matrix f, f.degree)
SheafMap * ZZ := SheafMap * RingElement := (f, r) -> r * f
SheafMap + SheafMap := (f, g) -> (
    if not parallelSheafMaps(f, g) then error "expected parallel sheaf maps";
    g = alignParallelSheafMap(f, g);
    if degree f =!= degree g then (
        if f == 0 then return g;
        if g == 0 then return f;
        error "expected homogeneous sheaf maps of the same degree");
    d := commonSheafMapCutoff {f, g};
    map(target f, source f, sheafMatrixAtCutoff(d, f) + sheafMatrixAtCutoff(d, g), d))
SheafMap - SheafMap := (f, g) -> f + (-g)

-- Keep one presentation change per receiving sheaf. A pruning hook may supply
-- a different comparison, so check the two arrows on a cache hit.
sheafPresentationMap = (F, G) -> (
    if variety F === variety G and module F === module G then return map(F, G, id_(module F));
    if F.cache#?(symbol sheafPresentationMap) then (
        (oldF, oldG, previous) := F.cache#(symbol sheafPresentationMap);
        if source previous === G and target oldF === prune F and target oldG === prune G
        and (F === target oldF or matrix oldF === matrix pruningComparison(F, target oldF))
        and (G === target oldG or matrix oldG === matrix pruningComparison(G, target oldG))
        then return previous);
    if variety F =!= variety G or F != G then error "expected composable sheaf maps";
    P := prune F;
    Q := prune G;
    a := pruningComparison(F, P);
    b := pruningComparison(G, Q);
    bridge := b;
    if P =!= Q then bridge = map(P, Q, inducedMap(module P, module Q)) * bridge;
    if F =!= P then bridge = if G === Q and Q === P then inverse a else inverse a * bridge;
    F.cache#(symbol sheafPresentationMap) = (a, b, bridge);
    bridge)

fullSheafIdentity = (cacheValue symbol fullSheafIdentity) (f ->
    source f === target f and matrix f === id_(module source f))

-- A representative of degree k sends M_{>=e} into N_{>=e+k}.
SheafMap * SheafMap := SheafMap => (f, g) -> (
    F := source f;
    G := target g;
    if F =!= G then (
        bridge := sheafPresentationMap(F, G);
        f = if fullSheafIdentity f then bridge else f * bridge;
        if fullSheafIdentity g then return f);
    m := matrix f;
    n := matrix g;
    if source m === target n then return map(target f, source g, m * n, g.degree);
    if f.degree === infinity or g.degree === infinity then return map(target f, source g,
        map(module target f, module source g, 0, Degree => degree m + degree n), g.degree);
    e := max(g.degree, f.degree - first degree n);
    T := sheafMapSource(e, module source g);
    map(target f, source g, m * inducedMap(source m, T, n), e))

preferredSheafMatrix := f -> f.cache#(symbol fullSheafMapRepresentative, f) ?? matrix f

-- factoring
-- Note: when f and g are endomorphisms, the sources and targets all agree,
-- so we need quotient and quotient' to distinguish them.
SheafMap // SheafMap := SheafMap => (f, g) -> quotient(f, g)
SheafMap \\ SheafMap := SheafMap => (g, f) -> quotient'(f, g)

-- The degree -s identification F -> F(s) lets the global Hom solver work
-- in degree zero even when the desired factor has nonzero matrix degree.
sheafFactorTwist := (F, s) -> (
    if s === 0 then return id_F;
    G := F(s);
    map(G, F, map(module G, module F, id_(module F), Degree => {-s})))

-- A factor may only exist on Proj. Work with degree-zero arrows there.
globalSheafFactor := (f, g, post) -> (
    -- Several arrows in a complex can factor through the same map. Only
    -- the right-hand side changes for fixed endpoints and homogeneous degree.
    key := (symbol globalSheafFactor, g, post);
    context := (source f, target f, degree f);
    if g.cache#?key then (
        saved := g.cache#key;
        if first saved === context then return (last saved) f);
    -- Division by a sheaf isomorphism needs only its inverse on a tail.
    inv := try inverse g;
    if inv =!= null then return if post then inv*f else f*inv;
    p := first degree f; q := first degree g;
    t := sheafFactorTwist(target f, p);
    b := if post then sheafFactorTwist(source g, p-q) else sheafFactorTwist(target g, q);
    g0 := if post then t*g*inverse b else b*g;
    -- Over a general base a lift through a mono exists iff the first
    -- projection of the pullback is invertible. Descent along an epi is dual.
    if not isField coefficientRing ring variety f then (
        f0 := t*f;
        legs := if post then (pullback(f0, g0)).cache.pullbackMaps
            else (pushout(f0, g0)).cache.pushoutMaps;
        j := try inverse first legs;
        if j === null then error "could not factor the representatives; a general global Hom solve requires a field";
        return if post then inverse b * last legs * j else inverse t * j * last legs * b);
    action := if post then Ext^0(source f, g0) else Ext^0(g0, target t);
    solveFactor := rhs -> (
        v := homomorphism'(t*rhs);
        (c, rem) := quotientRemainder(map(target action, source v, raw v), action);
        if rem != 0 then error "no sheaf map satisfies the requested factorization";
        h := homomorphism c;
        if post then inverse b*h else inverse t*h*b);
    g.cache#key = (context, solveFactor);
    solveFactor f)

quotient(SheafMap, SheafMap) := SheafMap => opts -> (f, g) -> (
    -- Solve g*h = f, transporting g to the common target first.
    if target g =!= target f then g = id_(target f) * g;
    B := module source g;
    m := matrix f; n := preferredSheafMatrix g;
    if f == 0 then return map(source g, source f,
        map(B, module source f, 0, Degree => degree f - degree g));
    h := try (
        q := if opts.Strategy =!= null then quotient(m, n, opts) else (
            (lifted, rem) := quotientRemainder(m, n);
            if rem == 0 and isSheafMapMatrix lifted then lifted else quotient(m, n, opts));
        if source n =!= B then q = inducedMap(B, source n) * q;
        map(source g, source f, q, f.degree));
    if h =!= null and g*h == f then return h;
    h = globalSheafFactor(f, g, true);
    if g*h != f then error "could not verify the sheaf factorization";
    h)

quotient'(SheafMap, SheafMap) := SheafMap => opts -> (f, g) -> (
    -- Solve h*g = f on a common source tail.
    if source g =!= source f then g = g * id_(source f);
    if f == 0 then return map(target f, target g,
        map(module target f, module target g, 0, Degree => degree f - degree g));
    d := commonSheafMapCutoff {f, g};
    h := try map(target f, target g,
        quotient'(sheafMatrixAtCutoff(d, f), sheafMatrixAtCutoff(d, g), opts));
    if h =!= null and h*g == f then return h;
    h = globalSheafFactor(f, g, false);
    if h*g != f then error "could not verify the sheaf factorization";
    h)

-- base change
-- FIXME: this is a kludge; should we define Section as the parent of SheafOfRings?
promote(SheafMap, Nothing)     := SheafMap => (f, O) -> if O === ring f         then f else error "base change of maps of sheaves is not yet implemented"
promote(SheafMap, RingElement) := SheafMap => (f, R) -> if R === ring variety f then f else error "base change of maps of sheaves is not yet implemented"

-- printing
-- TODO: use abbreviations for source and target
expression SheafMap := Expression => f -> (
    if (s := f.map) == 0 then expression 0
    else MapExpression { target f, source f, s })
net              SheafMap :=      net @@ expression
texMath          SheafMap :=  texMath @@ expression
toString         SheafMap := toString @@ expression
toExternalString SheafMap := toString @@ describe

-----------------------------------------------------------------------------
-- Lifting representatives to lower cutoffs
-----------------------------------------------------------------------------
-- Find h with h*a=b. Such a factorization is unique when a is an
-- isomorphism of sheaves and the target of b has no irrelevant torsion.
-- Module division can leave a remainder, so verify the factorization.
extendSheafMapMatrix := (b, a) -> (
    if a === id_(source a) then return b;
    if target a === target b and a == b and degree a === degree b then return id_(target a);
    h := quotient'(b, a);
    h = map(target b, target a, h, Degree => degree b - degree a);
    if isSheafMapMatrix h and h * a == b then h)

extensionAtCutoff := (f, d) -> (
    b := matrix f;
    extendSheafMapMatrix(b, inducedMap(sheafMapSource(d, module source f), source b)))

-- Keep the internal fixed-cutoff queries available for inspecting a particular lift.
isLiftable = method()
isLiftable(Matrix, Matrix) := (b, a) -> extendSheafMapMatrix(b, a) =!= null
isLiftable(SheafMap, ZZ) := (f, d) -> d >= f.degree or extensionAtCutoff(f, d) =!= null
lift' = method()
lift'(Matrix, Matrix) := Matrix => (b, a) -> (
    h := extendSheafMapMatrix(b, a);
    if h === null then error "the matrix does not factor through the given map";
    h)
lift'(SheafMap, ZZ) := SheafMap => (f, d) -> (
    if d >= f.degree then return map(target f, source f, f, Degree => d);
    h := extensionAtCutoff(f, d);
    if h === null then error "the map does not extend to the requested cutoff";
    map(target f, source f, h, d))


-- An extension at d restricts to every larger cutoff. Try the full
-- module first, then locate the first admissible cutoff by bisection.
minimalSheafMapLift = f -> (
    (F, G) := (source f, target f);
    M := module F;
    b := matrix f;
    if source b === M then return map(G, F, b);
    if b == 0 then return map(G, F, map(module G, M, 0, Degree => degree b));
    lo := sheafMapMinDegree M;
    hi := f.degree;
    e := extensionAtCutoff(f, lo);
    if e =!= null then return map(G, F, e);
    result := f;
    while lo + 1 < hi do (
        mid := (lo + hi) // 2;
        e = extensionAtCutoff(f, mid);
        if e === null then lo = mid else (hi = mid; result = map(G, F, e, mid)));
    result)

lift SheafMap := SheafMap => opts -> minimalSheafMapLift

-- If the module map fails, test the obstructions on Proj. Each bound is in
-- source degrees: an obstruction in degree j to a degree-k map disappears
-- from the source in degrees strictly greater than j-k.
inducedMapBound := (obstruction, k, message) -> (
    bound := vertexDegreeBound image obstruction;
    if bound === infinity then error("inducedMap: " | message);
    1 + bound - k)

inducedMapOnTail := (G, F, m, d, requestedDegree) -> (
    N := module G; M := module F;
    A := source m; B := target m;
    k := first degree m;
    -- Lift the new source generators modulo the old source relations. The
    -- targets compare in the quotient by both sets of ambient relations.
    -- A value in the requested target is unique on Proj precisely when
    -- its map to this common quotient has kernel supported at the vertex.
    U := coker relations A; V := coker(relations B | relations N);
    i := map(U,A,generators A);
    j := map(V,N,generators N);
    modA := inducedMap(coker i,U);
    modN := inducedMap(coker j,V);
    ambiguity := vertexDegreeBound ker j;
    if ambiguity === infinity then error "inducedMap: target coordinates are ambiguous on Proj";
    d = max(d, 1 + ambiguity - k, inducedMapBound(modA * map(U,cover M,generators M), 0,
            "new source does not lie in the original source on Proj"));
    while true do (
        T := sheafMapSource(d,M);
        a := map(U,cover T,generators T);
        u := a // i;
        if i*u != a then error "inducedMap: could not lift the source generators";
        values := map(V,cover T,generators B * cover(m*u),Degree => degree m);
        e := inducedMapBound(modN * values, k, "image does not lie in the target on Proj");
        if e <= d then (
            h := map(N,cover T,values // j,Degree => degree m);
            if j*h != values then error "inducedMap: could not recover the target coordinates";
            e = inducedMapBound(h * presentation T, k, "map does not descend through the source relations on Proj");
            if e <= d then (
                deg := if requestedDegree === null then degree m else requestedDegree;
                return map(G,F,map(N,T,h,Degree => deg),d)));
        d = e))

-- Keep the last induced map for a named source. Compare the
-- input map itself: distinct maps may share endpoints and even a cache.
protect lastInducedSheafMap
induceOnSheaves := (G, F, f, deg) -> (
    M := module F; N := module G;
    if F.cache.?lastInducedSheafMap then (
        (oldMap, oldDegree, previous) := F.cache.lastInducedSheafMap;
        if oldMap === f and oldDegree === deg and source previous === F and target previous === G then return previous);
    m := if f === null then id_(ambient M) else matrix f;
    -- A zero tail can be the rank-zero free module, which has lost the
    -- ambient presentation needed to induce a map from another source.
    if f =!= null and source m =!= module source f and source m == 0 then
        m = map(target m,module source f,0,Degree => degree m);
    d := if f === null or f.degree === infinity then sheafMapMinDegree M else f.degree;
    h := if f === null then (
        if ambient M =!= ambient N then error "inducedMap: expected the same ambient free module";
        if M === N and deg === null then id_M else try inducedMap(N,M,Degree => deg) else null)
    else (
        if ambient M =!= ambient module source f or ambient N =!= ambient target m
        then error "inducedMap: expected compatible ambient free modules";
        try inducedMap(N,sheafMapSource(d,M),m,Degree => deg) else null);
    -- Even with Verify=>false, unchecked module division can discard a
    -- remainder that vanishes only after restricting to a higher degree.
    result := if h =!= null then map(G,F,h,d) else inducedMapOnTail(G,F,m,d,deg);
    F.cache.lastInducedSheafMap = (f,deg,result);
    result)

inducedMap(CoherentSheaf, CoherentSheaf) := SheafMap => opts -> (G, F) -> (
    assertSameVariety(G, F);
    induceOnSheaves(G,F,null,opts.Degree))

inducedMap(CoherentSheaf, CoherentSheaf, SheafMap) := SheafMap => opts -> (G, F, f) -> (
    assertSameVariety(G, F, f);
    if G === target f and (opts.Degree === null or opts.Degree === degree f) then (
        if F === source f then return f;
        if source f === G and matrix f === id_(module G) then return inducedMap(G,F));
    induceOnSheaves(G,F,f,opts.Degree))

-----------------------------------------------------------------------------
-- Direct sums and components
-----------------------------------------------------------------------------
-- A full representative imposes no lower bound on the other summands.
-- A map with empty representative source extends by zero.
commonSheafMapCutoff = maps -> max apply(maps, f ->
    if source matrix f === module source f or f.degree === infinity then -infinity else f.degree)

sheafMatrixAtCutoff = (d, f) -> (
    m := matrix f;
    M := module source f;
    if f.degree === infinity and source m =!= M then m = map(module target f, M, 0, Degree => degree m);
    if d === -infinity then return m;
    T := sheafMapSource(d, M);
    if source m === T then m else m * inducedMap(source m, T))

-- Core block assembly assigns degree zero. Preserve the homogeneous
-- degree of the components; a zero block can be used in any degree.
gradedSheafBlocks = (m, blocks) -> (
    if all(blocks, b -> degree b === degree m) then return m;
    shifts := unique apply(select(blocks, b -> b != 0), degree);
    if #shifts > 1 then error "expected homogeneous blocks of the same degree";
    k := if #shifts == 0 then degree blocks#0 else shifts#0;
    map(target m, source m, m, Degree => k))

SheafMap.directSum = args -> (
    assert(#args>0);
    d := commonSheafMapCutoff args;
    blocks := if d === -infinity and all(args, f -> source matrix f === module source f)
        then apply(args, matrix) else apply(args, f -> sheafMatrixAtCutoff(d, f));
    DS := map(directSum apply(args, target), directSum apply(args, source),
        gradedSheafBlocks(directSum blocks, blocks), d);
    DS.cache.components = toList args;
    DS)

directSum SheafMap := SheafMap => phi -> directSum(1:phi)
SheafMap ++ SheafMap := SheafMap => (phi, psi) -> directSum(phi, psi)

components SheafMap := List => phi -> if phi.cache.?components then phi.cache.components else {phi}

-----------------------------------------------------------------------------
-- Tensors and exterior/symmetric powers
-----------------------------------------------------------------------------
-- Matrix tensor has a shortcut for the rank-one unit. The generator
-- coordinates are unchanged, but its returned matrix can still have the
-- original module endpoints instead of the named tensor presentations.
sheafTensorMatrix := (B, A, m, n) -> (
    h := m ** n;
    if source h === A and target h === B then h
    else map(B, A, raw h, Degree => degree m + degree n))

-- T -> M and U -> N become isomorphisms on Proj. Their tensor can
-- have both a kernel and a cokernel at the irrelevant ideal.
inverseTensorTail := (F, M, N, T, U) -> (
    cache := F.cache;
    key := symbol inverseTensorTail;
    if cache#?key then (
        (old, inv) := cache#key;
        if old === (M,N,T,U) then return inv);
    D := T ** U;
    i := sheafTensorMatrix(module F, D, inducedMap(M,T), inducedMap(N,U));
    h := inverse map(F, sheaf(variety F, D), i);
    cache#key = ((M,N,T,U),h);
    h)

tensorSheafMaps := (f, g) -> (
    assertSameVariety(f, g);
    F := source f ** source g; G := target f ** target g;
    M := module source f; N := module source g;
    m := preferredSheafMatrix f; n := preferredSheafMatrix g;
    unit := id_((ring m)^1);
    if m === unit and source m === M and F === source g and G === target g then return g;
    if n === unit and source n === N and F === source f and G === target f then return f;
    if m == 0 or n == 0 then return map(G, F,
        map(module G, module F, 0, Degree => degree m + degree n));
    T := source m; U := source n;
    if T === M and U === N then return map(G, F, sheafTensorMatrix(module G, module F, m, n));
    inv := inverseTensorTail(F,M,N,T,U);
    a := map(G, target inv, sheafTensorMatrix(module G, module target inv, m, n));
    a * inv)

-- Retain one partner per left operand, including for repeated tensor powers.
tensor(SheafMap, SheafMap) := SheafMap => (f, g) -> (
    key := (symbol tensor, f);
    if f.cache#?key then (
        (partner, previous) := f.cache#key;
        if partner === g then return previous);
    result := tensorSheafMaps(f, g);
    f.cache#key = (g, result);
    result)

SheafMap ** SheafMap      := SheafMap => (phi, psi) -> tensor(phi, psi)
SheafMap ** CoherentSheaf := SheafMap => (phi,   F) -> tensor(phi, id_F)
CoherentSheaf ** SheafMap := SheafMap => (F,   phi) -> tensor(id_F, phi)
-- Tensoring with the structure sheaf uses its rank-one module.
SheafMap ** SheafOfRings  := SheafMap => (phi, O) -> phi ** (O^1)
SheafOfRings ** SheafMap  := SheafMap => (O, phi) -> (O^1) ** phi

SheafMap^** ZZ := SheafMap => (f, n) -> (
    if n < 0 then error "SheafMap ^** ZZ: expected non-negative integer";
    if n == 0 then return id_((sheaf variety f)^1);
    if n == 1 then return f;
    -- Binary exponentiation can use several different partners for f.
    key := (symbol ^**, f);
    if f.cache#?key then (
        (old, value) := f.cache#key;
        if old === n then return value);
    h := BinaryPowerMethod(f, n, tensor, null, null);
    f.cache#key = (n,h);
    h)

-- TODO: move to Core
Matrix  ^** ZZ := Matrix   => (f, n) -> BinaryPowerMethod(f, n, tensor,
    f -> id_(module ring f),
    f -> error "Matrix ^** ZZ: expected non-negative integer")

-- Twisting translates the cutoff of a representative as well as its grading.
protect lastSheafTwist
SheafMap(ZZ) := SheafMap => (f, d) -> (
    if d === 0 then return f;
    key := (symbol lastSheafTwist, f);
    if f.cache#?key then (
        (shift, previous) := f.cache#key;
        if shift === d then return previous);
    L := (ring variety f)^{d};
    h := map((target f)(d), (source f)(d), matrix f ** id_L, Degree => f.degree - d);
    f.cache#key = (d,h);
    h)

-- A functional on the target pulls back by the transpose on the free covers.
-- For a presented module its dual consists of the functionals killing its relations.
dualSheafMatrix := m -> (
    t := transpose cover m;
    D := dual source m; E := dual target m;
    if target t === D and source t === E then t
    else inducedMap(D, E, t, Degree => degree m))

-- On a fixed tail, precomposition by its inclusion gives the same dual
-- comparison for every map represented there.
inverseDualTail := (D, DT, M, T) -> (
    key := symbol inverseDualTail;
    if D.cache#?key then (
        (context, inv) := D.cache#key;
        if context === (M,T) then return inv);
    i := map(DT, D, dualSheafMatrix inducedMap(M, T));
    h := inverse i;
    D.cache#key = ((M,T),h);
    h)

dualSheafAction := (f, opts) -> (
    D := dual source f; E := dual target f;
    if opts === options Hom then (
        m := preferredSheafMatrix f;
        M := module source f; T := source m;
        if m == 0 or module D == 0 or module E == 0 then return map(D, E,
            map(module D, module E, 0, Degree => degree m));
        a := dualSheafMatrix m;
        if T === M then return map(D, E, a);
        DT := sheaf(variety f, target a);
        return inverseDualTail(D, DT, M, T) * map(DT, E, a));
    -- Core's Hom options can change the presentations. Both Hom(M,R) and
    -- dual M realize functionals in the dual of the same free cover.
    h := sheafHom(f, OO_(variety f), opts);
    if target h =!= D then h = inducedMap(D, target h) * h;
    if source h === E then return h;
    comparison := inducedMap(E, source h);
    if opts.DegreeLimit === null or opts.DegreeLimit === {} then return h * inverse comparison;
    back := try inverse comparison;
    if back === null then error "dual: increase DegreeLimit to include the full source dual";
    h * back)

dual SheafMap := SheafMap => options(dual, Matrix) >> opts -> f -> (
    key := (symbol dual, f);
    if f.cache#?key then (
        (previousOpts, previous) := f.cache#key;
        if previousOpts === opts then return previous);
    h := dualSheafAction(f, opts);
    f.cache#key = (opts,h);
    h)

-- A free symmetric power uses weakly increasing tuples in engine order.
-- For a presented module, Core uses the ordered monomials in the degree-d
-- part of its symmetric algebra, modulo the relations of that algebra.
symmetricPowerMonomials := (d, M, A) -> (
    if isFreeModule M then return freeSymmetricMonomials(d, M);
    key := (symbol symmetricPowerMonomials, d);
    M.cache#key ??= matrix entries basis(d, A, SourceRing => ring M, Degree => {d, degreeLength ring M:0}))

symmetricPowerMatrix := (d, m) -> (
    M := source m; N := target m;
    P := sheafSymmetricPowerModule(d, M); Q := sheafSymmetricPowerModule(d, N);
    k := apply(degree m, e -> d*e);
    if numgens P == 0 or numgens Q == 0 or m == 0 then return map(Q, P, 0, Degree => k);
    if isFreeModule M and isFreeModule N and numrows m == 1
    then return map(Q, P, symmetricPower(d, m), Degree => k);
    -- Over a nonfield base the presentation uses all the monomials of the
    -- free cover. Substitution on covers descends modulo the power relations.
    integral := not isField coefficientRing ring m;
    F := if integral then cover N else N;
    A := symmetricAlgebra F;
    -- Substitute each column for a generator and expand over the base ring.
    -- This computes ordinary symmetric powers in every characteristic.
    images := if integral or isFreeModule M then symmetricPower(d, vars A * promote(cover m, A))
        else (
            B := symmetricAlgebra M;
            (symmetricAlgebra(A, B, m)) symmetricPowerMonomials(d, M, B));
    mons := symmetricPowerMonomials(d, F, A);
    c := last coefficients(images, Variables => gens A, Monomials => mons);
    map(Q, P, sub(c, ring m), Degree => k))

sheafPowerAction := (power, d, f, opts) -> (
    if d == 1 then return f;
    -- Consecutive uses of a differential need its same power. Keep the
    -- latest action for each functor, and distinguish exterior strategies.
    actionKey := (symbol sheafPowerAction, power);
    context := (f, d, opts);
    if f.cache#?actionKey then (
        (oldContext, previous) := f.cache#actionKey;
        if oldContext === context then return previous);
    X := variety f;
    M := module source f;
    N := module target f;
    onObject := L -> if power === symmetricPower then sheafSymmetricPowerModule(d, L) else exteriorPower(d, L, opts);
    P := sheaf(X, onObject M);
    if d <= 0 then return id_P;
    m := preferredSheafMatrix f;
    if M === N and m === id_M then return id_P;
    k := apply(degree m, e -> d*e);
    Q := sheaf(X, onObject N);
    if module P == 0 or module Q == 0 or m == 0 then return map(Q, P, map(module Q, module P, 0, Degree => k));
    onMatrix := h -> if power === symmetricPower then symmetricPowerMatrix(d, h) else (
        a := exteriorPower(d, h, opts);
        map(target a, source a, a, Degree => apply(degree h, e -> d*e)));
    T := source m;
    a := sheaf(X, onMatrix m);
    -- On Proj the power of a tail inclusion is an isomorphism. Its matrix
    -- can have a finite-length kernel as well as a finite-length cokernel.
    if T =!= M then (
        key := (symbol sheafPowerAction, power, d, opts, X, M);
        compare := T.cache#key ??= inverse sheaf(X, onMatrix inducedMap(M, T));
        a = a * compare);
    f.cache#actionKey = (context, a);
    a)

exteriorPower (ZZ, SheafMap) := SheafMap => o -> (d, f) -> (
    if d > 1 and o.Strategy =!= null and not RawMinorsStrategyCodes#?(o.Strategy)
    then error "unrecognized strategy for computing exterior minors";
    sheafPowerAction(exteriorPower, d, f, o))
symmetricPower(ZZ, SheafMap) := SheafMap =>      (d, f) -> sheafPowerAction(symmetricPower, d, f, null)

-----------------------------------------------------------------------------
-- inverse
-----------------------------------------------------------------------------
-- Core's matrix inverse can return a right inverse of a split surjection.
twoSidedSheafMatrixInverse = m -> (
    h := if m.cache.?inverse then m.cache.inverse else if isIsomorphism m then inverse m;
    if h =!= null and degree h === -degree m and isSheafMapMatrix h
    and h * m == id_(source m) and m * h == id_(target m) then h)

-- For a standard graded algebra over a general base, vertex support need
-- not have dimension zero. Find an exponent of the irrelevant ideal that
-- kills M. If J^e M = 0 and M is generated in degrees <= d, then
-- M vanishes in degrees >= d+e. Return infinity if M has support on Proj.
vertexDegreeBound = M -> (
    if M == 0 then return -infinity;
    R := ring M;
    if isField coefficientRing R then return (
        if dim M > 0 then infinity else max flatten exponents numerator hilbertSeries(M, Reduce => true));
    J := ideal vars R; I := annihilator M;
    d := max flatten degrees M;
    while I != ideal(1_R) do (
        nextI := I : J;
        if nextI == I then return infinity;
        I = nextI;
        d = d + 1);
    d - 1)

inverse SheafMap := SheafMap => f -> SheafMap.InverseMethod f
SheafMap.InverseMethod = (cacheValue symbol inverse) (f -> (
    m := matrix f;
    t := -infinity;
    h := twoSidedSheafMatrixInverse m;
    if h === null then (
        -- For degree k, m maps source degree j to target degree j + k.
        -- Restrict past the last nonzero pieces of both kernel and cokernel.
        R := ring m;
        if not isStandardGraded R
        then error "inversion by truncation requires a standard graded coordinate ring";
        K := ker m;
        C := coker m;
        k := first degree m;
        t = 1 + max(vertexDegreeBound K + k, vertexDegreeBound C);
        if t === infinity then error "sheaf map is not an isomorphism";
        P := sheafMapSource(t - k, source m);
        Q := sheafMapSource(t, target m);
        h = twoSidedSheafMatrixInverse inducedMap(Q, P, m, Degree => degree m);
        if h === null then error "unable to invert the truncated module map");
    result := map(source f, target f, h, t);
    result.cache.inverse ??= f;
    result))

SheafMap#1 = f -> (
    if source f === target f then id_(target f)
    else error "expected source and target to agree")
SheafMap^ZZ := SheafMap => BinaryPowerMethod

-----------------------------------------------------------------------------
-- sheafHom and Hom
-----------------------------------------------------------------------------
-- Maps with the same source tail share this comparison even when their
-- matrices differ. Keep only the latest comparison in each variance.
inverseHomTail := (X, M, T, N, precompose, opts) -> (
    key := (symbol inverseHomTail, precompose);
    context := (X, M, T, N, opts);
    if T.cache#?key then (
        old := T.cache#key;
        if first old === context then return last old);
    i := inducedMap(M, T);
    comparison := if precompose then Hom(i, N, opts) else Hom(N, i, opts);
    h := inverse sheaf(X, comparison);
    T.cache#key = (context, h);
    h)

internalHomAction := (f, g, opts) -> (
    X := variety f;
    m := preferredSheafMatrix f; n := preferredSheafMatrix g;
    H := Hom(target m, source n, opts);
    -- On presentations the two module Hom actions compose to this single
    -- tensor matrix. Its restriction acts on every Hom generator at once.
    h := if m === id_(source m) and n === id_(source n) then id_(sheaf(X, H))
        else sheaf(X, inducedMap(Hom(source m, target n, opts), H, transpose cover m ** n, Verify => false));
    -- Each tail inclusion becomes an isomorphism on Proj. Transport the
    -- module action u |-> n*u*m back to the Hom sheaves of the named objects.
    B := module source g;
    if source n =!= B then h = h * inverseHomTail(X, B, source n, target m, false, opts);
    A' := module source f;
    if source m =!= A' then h = inverseHomTail(X, A', source m, target n, true, opts) * h;
    h)

sheafHom(SheafMap, SheafMap) := SheafMap => opts -> (f, g) -> (
    assertSameVariety(f, g);
    if opts.DegreeLimit === null or opts.DegreeLimit === {} then return internalHomAction(f, g, opts);
    -- A degree limit can omit generators of an intermediate Hom even when
    -- both endpoints are complete. Apply the limit only at the named ends.
    h := internalHomAction(f, g, options Hom ++ {MinimalGenerators => opts.MinimalGenerators});
    H := sheafHom(target f, source g, opts); K := sheafHom(source f, target g, opts);
    if source h =!= H then h = h * inducedMap(source h, H);
    if target h === K then return h;
    B := module target h;
    q := inducedMap(B / image inducedMap(B, module K), B);
    obstruction := image(q * matrix h);
    if obstruction != 0 then (
        d := vertexDegreeBound obstruction;
        if d === infinity then error "sheafHom: increase DegreeLimit to include the image in the target";
        h = map(target h, H, h, Degree => max(h.degree, 1 + d - first degree h)));
    map(K, H, inducedMap(module K, source matrix h, matrix h), h.degree))
sheafHom(SheafMap, CoherentSheaf) := SheafMap => o -> (phi, F) -> sheafHom(phi, id_F, o)
sheafHom(CoherentSheaf, SheafMap) := SheafMap => o -> (F, phi) -> sheafHom(id_F, phi, o)
sheafHom(SheafMap, SheafOfRings)  := SheafMap => o -> (phi, O) -> sheafHom(phi, id_(O^1), o)
sheafHom(SheafOfRings, SheafMap)  := SheafMap => o -> (O, phi) -> sheafHom(id_(O^1), phi, o)

-- See [Hartshorne, Ch. III Exercise 6.1, pp. 237]
-- TODO: these three calls could be simpler, but F^1 erases cached info of F
Hom(SheafOfRings, SheafOfRings)  := Module => opts -> (O, O') -> Hom(O^1, O'^1, opts)
Hom(SheafOfRings, CoherentSheaf) := Module => opts -> (O, G)  -> Hom(O^1, G, opts)
Hom(CoherentSheaf, SheafOfRings)  := Module => opts -> (F, O) -> Hom(F, O^1, opts)
-- Express the global-section basis of the internal Hom in a module Hom
-- that acts on one common source. Keep the order of the global sections.
protect sheafHomCoordinates
sheafHomBasis = (P, Q) -> (
    M := module P; N := module Q; X := variety P;
    A := sheafHom(P, Q);
    H := prune A;
    u := pruningComparison(A, H);
    B := globalHomSectionBasis module H;
    if A === H then return (M, B);
    if source matrix u === module A then (
        (C, rem) := quotientRemainder(B, matrix u);
        if rem == 0 then return (M, C));
    -- The default pruned target contains all its twisted sections in
    -- degrees >= 0. Restrict M there so every degree-zero section acts.
    D := sheafMapSource(0, M);
    r := Hom(inducedMap(M, D), N);
    -- B represents sections O^r -> H. Transport them into Hom(D,N);
    -- each column now has a genuine module representative on D.
    h := lift(sheaf(X, r) * inverse u * sheaf(X, B));
    if source matrix h =!= source B then error "could not lift the global Hom basis to its source tail";
    (D, matrix h))

Hom(CoherentSheaf, CoherentSheaf) := Module => opts -> (F, G) -> (
    Y := youngest((module F).cache.cache, (module G).cache.cache);
    key := (Hom, F, G, opts);
    if Y#?key then return Y#key;
    assertSameVariety(F, G);
    R := ring variety F;
    if not (isProjective variety F and isAffineRing R and isField coefficientRing R and isStandardGraded R)
    then error "global Hom coordinates require a standard graded projective scheme over a field";
    e := opts.DegreeLimit;
    if e =!= null and e =!= {} and not (
        (instance(e, ZZ) and e >= 0) or (instance(e, List) and #e === 1 and instance(e#0, ZZ) and e#0 >= 0))
    then error "expected a degree limit that includes degree zero";
    P := prune F; Q := prune G;
    basisCache := youngest((module P).cache.cache, (module Q).cache.cache);
    (D, B) := basisCache#(symbol sheafHomBasis, P, Q) ??= sheafHomBasis(P, Q);
    N := module Q;
    U := Hom(D, N, opts);
    if target B =!= U then B = inducedMap(U, source B, B);
    d := sheafMapMinDegree D;
    V := (coefficientRing R)^(numColumns B);
    u := pruningComparison(F, P); v := pruningComparison(G, Q);
    evaluate := c -> (
        if c == 0 then return map(G, F, 0);
        m := map(Q, P, U.cache.homomorphism(B * c), d);
        if F =!= P then m = m * u;
        if G =!= Q then m = inverse v * m;
        m);
    -- The callback belongs to this ordered pair. Equal-rank free modules over
    -- the coefficient field can compare equal and still have different callbacks.
    previous := null;
    V.cache.homomorphism = c -> (
        if previous =!= null and previous#0 === c then return previous#1;
        h := evaluate c;
        previous = (c, h);
        h);
    -- Maps in a complex often share a cutoff. Reuse the restricted basis
    -- and its division data, retaining only the most recent proper tail.
    lastTail := null;
    V.cache#(symbol sheafHomCoordinates) = f -> (
        if degree f =!= {0} then (
            if f == 0 then return map(V, (ring V)^1, 0);
            error "expected a map of degree zero; twist the target to absorb the matrix degree");
        if G =!= Q then f = v * f;
        if F =!= P then f = f * inverse u;
        m := matrix f;
        if m == 0 then return map(V, (ring V)^1, 0);
        t := max(f.degree, d);
        T := sheafMapSource(t, module P);
        if source m =!= T then m = m * inducedMap(source m, T);
        basisOnT := if T === D then B else (
            saved := lastTail;
            if saved =!= null and saved#0 === T then saved#1 else (
                restricted := Hom(inducedMap(D, T), N, opts) * B;
                lastTail = (T, restricted);
                restricted));
        w := homomorphism'(m, opts);
        -- The adjoint and the restricted basis can use different generators
        -- of the same module Hom, particularly with MinimalGenerators => false.
        if target w =!= target basisOnT then w = inducedMap(target basisOnT, source w, w);
        c := quotient(w, basisOnT, Strategy => "Reflexive");
        if basisOnT * c != w then error "the representative does not lie in the global Hom basis";
        map(V, (ring V)^1, sub(c, ring V)));
    V.cache.formation = FunctionApplication {Hom, (F, G)};
    V.cache.Ext = (0, F, G);
    Y#key = V)

homomorphism' SheafMap := opts -> f -> (
    f.cache#(symbol sheafHomCoordinates, f, opts) ??= (
        V := Hom(source f, target f, opts);
        V.cache#(symbol sheafHomCoordinates)(f)))

-----------------------------------------------------------------------------
-- homology
-----------------------------------------------------------------------------
sheafMapHomology := (g, f) -> (
    m := preferredSheafMatrix g;
    n := preferredSheafMatrix f;
    if m == 0 then return cokernel f;
    if n == 0 then return kernel g;
    X := variety g;
    -- Over a general base the dimension of a vertex-supported module can
    -- be positive. Preserve the direct strict-complex test on a common tail.
    if source m =!= target n and not isField coefficientRing ring m then (
        d := max(f.degree, g.degree - first degree n);
        n = inducedMap(source m, sheafMapSource(d, module source f), n));
    if source m === target n then (
        h := m*n;
        if h == 0 then (
            -- Core builds the subquotient directly for a new strict pair.
            -- Reuse the cycle module when varying the incoming differential.
            if not g.cache.?lastSheafHomology and not m.cache.?kernel
            then return sheaf(X, homology(m, n)))
        else (
            J := image h; R := ring h;
            vertex := if isField coefficientRing R then dim J <= 0
                else saturate(annihilator J, ideal vars R) == ideal(1_R);
            if not vertex then error "expected consecutive sheaf maps to compose to zero"));
    -- Work inside the named middle module. On Proj the boundaries must
    -- lie in the cycles. This allows (I+K)/K to have finite length.
    K := kernel m;
    I := image n;
    if source m =!= target n then (
        if ambient K =!= ambient I or relations K =!= relations I then
            K = image(inducedMap(target n, source m) * inducedMap(source m, K));
        if dim(I/K) > 0 then error "expected consecutive sheaf maps to compose to zero");
    -- Module division represents (K+I)/I, which sheafifies to ker(g)/im(f).
    sheaf(X, K/I))

protect lastSheafHomology
homology(SheafMap, SheafMap) := CoherentSheaf => opts -> (g, f) -> (
    if target f =!= source g then return homology(g, id_(source g)*f, opts);
    if g.cache.?lastSheafHomology then (
        lastPair := g.cache.lastSheafHomology;
        if lastPair#0 === g and lastPair#1 === f then return lastPair#2);
    H := sheafMapHomology(g, f);
    g.cache.lastSheafHomology = (g, f, H);
    H)

-----------------------------------------------------------------------------
-- Cohomology of sheaf maps
-----------------------------------------------------------------------------

-- A degree-zero basis column may contain signs or several terms. Recover the
-- coefficients in the actual basis, including relations in the graded module.
coordinatesInDegreeZeroBasis := (images, B) -> (
    c := quotient(images, B, Strategy => "Reflexive");
    if B*c != images then error "images do not lie in the specified degree-zero basis";
    sub(c, coefficientRing ring B))

-- Object cohomology uses the ordered degree-zero basis in the cached section module.
projectiveGlobalSectionsMap = f -> (
    (F, G) := (source f, target f);
    X := variety f;
    BF := basis(0, HH^0(F(>=0)));
    BG := basis(0, HH^0(G(>=0)));
    u := F.cache#(SaturationMap, 0);
    v := G.cache#(SaturationMap, 0);
    m := matrix f;
    -- First express the source sections in the original presentation, then
    -- transport their images to the target's section module. Those sections
    -- extend to degree zero even if the given matrix needs a proper truncation.
    b := if u === id_(source u) and source m === source u then v * m * BF
    else (
        toSource := inverse sheaf(X,u);
        evaluated := lift(sheaf(X,v) * f * toSource * sheaf(X,BF));
        if source matrix evaluated =!= source BF then error "could not lift the images of the global sections";
        matrix evaluated);
    coordinatesInDegreeZeroBasis(b, BG))

-- For p > 0, H^p(F) is the dual of the degree-zero part of
-- Ext^(n-p)(M, S(-n-1)) over the ambient polynomial ring S.
projectiveHigherCohomologyMap = (p, f) -> (
    phi := matrix f;
    M := module source f;
    push := h -> (
        if instance(ring h, PolynomialRing) then return h;
        D := flattenModule source h;
        E := flattenModule target h;
        map(E, D, lift(cover h, ring E), Degree => degree h));
    g := push phi;
    S := ring g;
    n := dim S - 1;
    w := S^{-n-1};
    -- Keep the Ext presentations used for the two object bases.
    action := h -> (
        e := Ext^(n-p)(h, w, MinimalGenerators => false);
        B := basis(0, target e);
        v := e * basis(0, source e);
        transpose coordinatesInDegreeZeroBasis(v, B));
    a := action g;
    if source phi === M then a else (
        -- The inclusion of the representing source tail induces an isomorphism.
        D := source phi;
        key := (symbol projectiveHigherCohomologyMap, p);
        if not M.cache#?key or M.cache#key#0 =!= M or M.cache#key#1 =!= D then (
            i := push inducedMap(M, D);
            t := action i;
            if numrows t != numcols t then error "the source truncation changed the cohomology dimension";
            M.cache#key = (M, D, inverse t));
        a * M.cache#key#2))

cohomology(ZZ,                    SheafMap) := Matrix => opts -> (p,    f) -> cohomology(p, variety f, f, opts)
cohomology(ZZ, ProjectiveVariety, SheafMap) := Matrix => opts -> (p, X, f) -> (
    checkVariety(X, f);
    R := ring X;
    if not (isStandardGraded R and isField coefficientRing R)
    then error "cohomology of a sheaf map requires a standard graded projective scheme over a field";
    f.cache#(cohomology, p, f) ??= (
        shifted := degree f =!= {0};
        if shifted and f != 0 then error "expected a degree-zero sheaf map; twist the target to absorb the matrix degree";
        U := HH^p(source f); V := HH^p(target f);
        if shifted or rank U == 0 or rank V == 0 or matrix f == 0 then map(V, U, 0)
        else map(V, U, if p == 0 then projectiveGlobalSectionsMap f else projectiveHigherCohomologyMap(p, f))))

-- Global Hom coordinates are the degree-zero basis of the pruned internal
-- Hom of the two pruned sheaves (see sheafHomBasis). Apply the induced
-- map to all basis columns together, in precisely those presentations.
globalExtZeroMap := (f, g, U, V) -> (
    h := sheafHom(prune f, prune g);
    if degree h =!= {0} and h != 0 then error "expected total map degree zero (twist the endpoints to absorb the matrix degree)";
    if rank U == 0 or rank V == 0 or degree h =!= {0} or matrix h == 0 then return map(V, U, 0);
    -- Equal-rank spaces can have different Ext formations and evaluators.
    if fullSheafIdentity h then return map(V, U, raw id_U);
    B := U.cache#(symbol globalHomSectionBasis);
    C := V.cache#(symbol globalHomSectionBasis);
    if module source h =!= target B or module target h =!= target C then h = prune h;
    m := matrix h;
    images := if source m === target B then m*B
        else if h.degree <= 0 then m * inducedMap(source m, source B, B) else (
        sections := lift(h * sheaf(variety h, B));
        if source matrix sections =!= source B then error "could not lift the images of the global Hom basis";
        matrix sections);
    map(V, U, coordinatesInDegreeZeroBasis(images, C)))

-- Restrict the named basis along a change of Smith cutoff in the first
-- variable. These are degree-zero columns of the graded module Ext.
workingExtBasis := (i, V, D, N, T) -> (
    (M, B) := V.cache.globalExtBasis;
    if D === M and T === N then return B;
    -- Endomorphisms can need two comparisons on the same group. Retain
    -- the last ordinary restriction and the last lift through a target tail.
    key := (symbol workingExtBasis, T === N);
    if V.cache#?key then (
        old := V.cache#key;
        if old#0 === D and old#1 === T then return old#2);
    images := if D === M then B else Ext^i(inducedMap(M, D), N, MinimalGenerators => false) * B;
    if T =!= N then (
        inc := Ext^i(D, inducedMap(N, T), MinimalGenerators => false);
        C := basis(0, source inc);
        images = C * coordinatesInDegreeZeroBasis(images, inc*C));
    V.cache#key = (D, T, images);
    images)

-- Chain lifts can be reused when only the other arrow changes. Keep one
-- graded action per variance on the original representative.
gradedExtAction := (i, representative, a, b) -> (
    key := (symbol gradedExtAction, instance(a, Matrix));
    context := (i, a, b);
    if representative.cache#?key then (
        old := representative.cache#key;
        if first old === context then return last old);
    h := Ext^i(a, b, MinimalGenerators => false);
    representative.cache#key = (context, h);
    h)

Ext(ZZ, SheafMap, CoherentSheaf) :=
Ext(ZZ, SheafMap, SheafOfRings) :=
Ext(ZZ, SheafMap, SheafMap) :=
Ext(ZZ, SheafOfRings, SheafMap) :=
Ext(ZZ, CoherentSheaf, SheafMap) := Matrix => opts -> (i, f, g) -> (
    assertSameVariety(f, g);
    if not isStandardGraded ring variety f then error "global Ext on maps requires a standard graded coordinate ring";
    pre := instance(f, SheafMap); post := instance(g, SheafMap);
    A := if pre then target f else f; A' := if pre then source f else f;
    B := if post then source g else g; B' := if post then target g else g;
    U := Ext^i(A, B, opts); V := Ext^i(A', B', opts);
    if i === 0 then return globalExtZeroMap(f, g, U, V);
    if i < 0 then return map(V, U, 0);
    m := if pre then preferredSheafMatrix f else id_(module A);
    n := if post then preferredSheafMatrix g else id_(module B);
    if degree m + degree n =!= {0} then (
        if zeroSheafMatrix m or zeroSheafMatrix n then return map(V, U, 0);
        error "expected total map degree zero (twist the endpoints to absorb the matrix degree)");
    if rank U == 0 or rank V == 0 or m == 0 or n == 0 then return map(V, U, 0);
    fixedSource := source m === module A' and m === id_(module A);
    postIdentity := n === id_(source n);
    if fixedSource and source n === module B and postIdentity then return map(V, U, raw id_U);

    -- For s >= the cutoff of g, a minimal resolution of A_{>=s} has
    -- generator degrees >= s throughout. Replacing B by the source tail
    -- of n induces an isomorphism on the degree-zero Hom cochain spaces.
    s := U.cache.TruncateDegree;
    if source n =!= module B then s = max(s, g.degree);
    if fixedSource then s = max(s, V.cache.TruncateDegree);
    t := max(V.cache.TruncateDegree, s - first degree m);
    if source m =!= module A' then t = max(t, f.degree);
    D := if s === U.cache.TruncateDegree then first U.cache.globalExtBasis else globalExtSourceAt(s, module A);
    D' := if fixedSource then D else if t === V.cache.TruncateDegree then first V.cache.globalExtBasis else globalExtSourceAt(t, module A');
    images := workingExtBasis(i, U, D, module B, source n);
    -- Compose on graded Ext before extracting coordinates. The two
    -- internal degrees may cancel, even when neither is zero.
    if not fixedSource then (
        a := if target m === D and source m === D' then m else inducedMap(D, D', m, Degree => degree m);
        images = gradedExtAction(i, m, a, source n) * images);
    if not postIdentity then images = gradedExtAction(i, n, D', n) * images;
    columns := workingExtBasis(i, V, D', module B', module B');
    map(V, U, raw coordinatesInDegreeZeroBasis(images, columns)))

-*
-- internal method for modules only
-- TODO: move this to Complexes?
ExtLES = method(Options => {LengthLimit => null})
ExtLES(Module, Matrix, Matrix) := ComplexMap => opts -> (M, g, f) -> (
    F := freeResolution(M, opts);
    longExactSequence(Hom(F, g), Hom(F, f)))
ExtLES(Matrix, Matrix, Module) := ComplexMap => opts -> (g, f, N) -> (
    (g', f') := horseshoeResolution(g, f, opts);
    G := freeResolution(N, opts);
    -- TODO: the indexing on opts.Concentration needs to be negated
    longExactSequence(Hom(f', G), Hom(g', G)))
*-

--TODO: RHom(ZZ, SheafComplex, SheafComplex)
--TODO: TorLongExactSequence

-- Given f: G -> H, leading to SES 0 -> ker f -> G -> im f -> 0 and F a sheaf,
-- this method returns the long exact sequence in cohomology;
-- the concentration argument will give Ext^(lo) -> ... -> Ext^(hi)
-*
ExtLongExactSequence = method(Options => {Concentration => null})
ExtLongExactSequence(CoherentSheaf, SheafMap)           := Matrix => opts -> (F, f) ->
    ExtLongExactSequence(F, inducedMap(image f, source f, f), inducedMap(source f, ker f), opts)
ExtLongExactSequence(CoherentSheaf, SheafMap, SheafMap) := Matrix => opts -> (F, f, g) -> (
    d := dim variety F;
    e := 0; -- this is a sum of twists bound
    (lo, hi) := if opts.Concentration =!= null then opts.Concentration else (0, d);
    if not instance(variety F, ProjectiveVariety)
    then error "expected sheaves on a projective variety";
    if target g =!= source f then error "expected target g = source f";
    M := module F;
    -- 0 <— N1 <— N2 < — N3 <— 0
    N2 := module source f;
    N1 := module target f;
    N3 := module source g;
    R := ring M;
    if not isAffineRing R
    then error "expected sheaves on a variety over a field";
    l := max(
	l1 := min(dim N1, max(hi, 0)),
	l2 := min(dim N2, max(hi, 0)),
	l3 := min(dim N3, max(hi, 0)));
    P1 := resolution flattenModule N1;
    P2 := resolution flattenModule N2;
    P3 := resolution flattenModule N3;
    p := max(
	p1 := length P1,
	p2 := length P2,
	p3 := length P3);
    n := dim ring P1 - 1;
    -- in the first case the spectral sequence degenerates
    if p >= n-l then (
	-- the "regularity" between n-l and p indices
	a1 := max apply(n - l1 .. p1, j -> (max degrees P1_j)#0 - j);
	a2 := max apply(n - l2 .. p2, j -> (max degrees P2_j)#0 - j);
	a3 := max apply(n - l3 .. p3, j -> (max degrees P3_j)#0 - j);
	r := max(a1, a2, a3) - e - hi + 1;
        --need to truncate M in a way related to invariants of ker f
        --probably just add in l3, P3, etc., take max as above
	M = truncate(r, M, MinimalGenerators => false));
    -- TODO: can we truncate at the regularity of homology(f,g) instead?
    reg := 1 + max(regularity coker matrix f, regularity ker matrix g);
    -- TODO: verify the Base of the complex
    -- TODO: should lo be used somewhere?
    part_0 ExtLES(M,
	truncate(reg,    matrix f, MinimalGenerators => false),
	subtruncate(reg, matrix g, MinimalGenerators => false),
	LengthLimit => hi + 1))

-- Given f: G -> H, leading to SES 0 -> ker f -> G -> im f -> 0 and F a sheaf,
-- this returns the connecting homomorphism Ext^i(F, im f) -> Ext^(i+1)(F, ker f)
connectingExtMap(ZZ, CoherentSheaf, SheafMap) := Matrix => opts -> (m, F, f0) -> (
    f := inducedMap(image f0, source f0, f0);
    g := inducedMap(source f, ker f);
    h := ExtLongExactSequence(F, f, g,
	Concentration => (m, m + 1));
    h.dd_(-3*m))
*-

-----------------------------------------------------------------------------
-- Yoneda Ext
-----------------------------------------------------------------------------

-*
yonedaSheafExtension = method()
yonedaSheafExtension Matrix := Complex => f -> (
    E := target f; -- Ext^d(F,G)
    (d, F, G) := if (try first formation E) === Ext then last formation E
    else error "expected target of map to be an Ext^d(F,G) module";
    X := variety F;
    r := E.cache.TruncateDegree;
    M := truncate(r, module F, MinimalGenerators => false);
    E' := Ext^d(M, module G);
    f' := basis(0, E') * f;
    C := yonedaExtension f';
    complex apply(d + 1, i -> sheaf_X C.dd_(i+1)))
*-

--yonedaSheafExtension' = method(Options => options Ext.argument)
--yonedaSheafExtension' Complex := Matrix => opts -> C -> ()

///
    C := freeResolution(, LengthLimit => d+1)
    inducedMap(G, sheaf(X, C_d))
    -- K := sheaf(X, image C.dd_d);
    -- i := inducedMap(sheaf(X, C_(d-1)), K);
    -- TODO: need connecting map here
    -- c := map(E, Hom(K, G), ); -- ???
    -- FIXME: cheating here
    b := homomorphism f;
    P := pushout(i, b);
    -- TODO: add this constructor
    i1 := map-- depends on truncate methods
    (module P, C_0, matrix first P.cache.pushoutMaps);
    i2 := map(P, G, matrix last P.cache.pushoutMaps);
    p1 := map(F, P, transpose cover i1 // transpose cover (augmentationMap C)_0);
    (p1, i2))
///

-----------------------------------------------------------------------------
-- Prune
-----------------------------------------------------------------------------

prune SheafMap := minimalPresentation SheafMap := SheafMap => opts -> f -> (
    key := symbol minimalPresentation => opts;
    if f.cache#?(key, f) then return f.cache#(key, f);
    (F, G) := (source f, target f);
    m := preferredSheafMatrix f;
    if m =!= matrix f then return f.cache#(key, f) = prune(map(G, F, m), opts);
    (P, Q) := (prune(F, opts), prune(G, opts));
    if P === F and Q === G and source m === module F and f.degree === sheafMapMinDegree module F
    then return f.cache#(key, f) = f;
    u := pruningComparison(F, P, opts);
    v := pruningComparison(G, Q, opts);
    g := v * f;
    -- Compare the two maps on the same truncation of the original source.
    d := commonSheafMapCutoff {g, u};
    a := sheafMatrixAtCutoff(d, u);
    b := sheafMatrixAtCutoff(d, g);
    h := if b == 0 then map(Q, P, map(module Q, module P, 0, Degree => degree b))
        else (
        e := extendSheafMapMatrix(b, a);
        if e =!= null then map(Q, P, e) else minimalSheafMapLift(g * inverse u));
    f.cache#(key, f) = h;
    h.cache#(key, h) = h;
    h)

-----------------------------------------------------------------------------
-- Things to move to the Core
-----------------------------------------------------------------------------

-----------------------------------------------------------------------------
-- pullback and pushout and concatenation
-----------------------------------------------------------------------------

-- Module matrix assembly uses generator coordinates. Each block column
-- must use one source presentation, and each block row one target.
SheafMap.concatBlocks = maps -> (
    rows := apply(toList maps, toList);
    if not isTable rows or #rows == 0 or #(rows#0) == 0 then error "expected a nonempty rectangular table of sheaf maps";
    sources := apply(rows#0, source);
    targets := apply(rows, row -> target row#0);
    rows = apply(rows, targets, (row, G) -> apply(row, sources, (f, F) -> (
        if source f =!= F then f = f * id_F;
        if target f === G then f else id_G * f)));
    d := commonSheafMapCutoff flatten rows;
    blocks := applyTable(rows, f -> sheafMatrixAtCutoff(d, f));
    m := gradedSheafBlocks(matrix blocks, flatten blocks);
    map(if #targets == 1 then targets#0 else directSum targets,
        if #sources == 1 then sources#0 else directSum sources, m, d))

SheafMap |  SheafMap := SheafMap => SheafMap.concatCols = maps -> SheafMap.concatBlocks {toList maps}
SheafMap || SheafMap := SheafMap => SheafMap.concatRows = maps -> SheafMap.concatBlocks apply(maps, f -> {f})
-- Note: this is (symbol matrix, SheafMap), not (matrix, SheafMap)!
SheafMap.matrix = opts -> SheafMap.concatBlocks

-- Core's uniform-list dispatcher caches mutable inputs. Sheaf maps are
-- immutable. Keep only the last diagram of each kind on its first arrow.
cachedSheafDiagram := (op, endpoint, build) -> args -> (
    f := first args;
    key := (op, f);
    if f.cache#?key then (
        previous := f.cache#key;
        if first previous === args then return last previous);
    result := build args;
    -- A change of presentation can depend on an externally supplied pruning map.
    if same apply(args, endpoint) then f.cache#key = (args, result);
    result)

-- Each diagram owns its formation and its legs, even when another diagram
-- gives the same module (in particular for singletons and zero objects).
diagramSheaf := (X, M, op, args) -> (
    form := FunctionApplication(op, args);
    F := new CoherentSheaf from {
        symbol variety => X, symbol module => M,
        symbol formation => form, symbol cache => new CacheTable};
    F.cache.formation = form;
    F)

-- The i-th projection/inclusion of the actual direct sum presentations.
-- Keep generator coordinates even when a summand is a subquotient or zero.
diagramSummands := (modules, sumModule, projections) -> (
    start := 0;
    apply(modules, M -> (
        next := start + numgens M;
        cols := toList(start .. next - 1);
        start = next;
        if projections then map(M, sumModule, (cover sumModule)^cols)
        else map(sumModule, M, (cover sumModule)_cols))))

diagramMatrices := maps -> (
    if same apply(maps, degree) then return maps;
    shifts := unique apply(select(maps, m -> m != 0), degree);
    if #shifts > 1 then (
        -- An arrow supported only at the irrelevant ideal is zero on Proj.
        maps = apply(maps, m -> if m != 0 and zeroSheafMatrix m then map(target m, source m, 0) else m);
        shifts = unique apply(select(maps, m -> m != 0), degree);
        if #shifts > 1 then error "expected a common homogeneous degree; twist the endpoints first");
    k := if #shifts === 0 then degree first maps else first shifts;
    apply(maps, m -> if degree m === k then m else map(target m, source m, 0, Degree => k)))

pullback(SheafMap, SheafMap) := CoherentSheaf => {} >> o -> (f, g) -> pullback {f, g}
SheafMap.pullback = cachedSheafDiagram(pullback, target, args -> (
    X := variety first args;
    C := target first args;
    if #args === 1 then (
        A := source first args;
        one := diagramSheaf(X, module A, pullback, args);
        one.cache.pullbackMaps = {map(A, one, id_(module A))};
        return one);
    fs := apply(args, f -> if target f === C then f else id_C * f);
    ms := diagramMatrices apply(fs, preferredSheafMatrix);
    -- Each source tail sheafifies to its own named summand. No common
    -- cutoff across unrelated source modules is needed.
    domains := apply(ms, source);
    S := directSum domains;
    projections := diagramSummands(domains, S, true);
    h := if #ms === 2 then concatCols {ms#0, -ms#1} else (
        fsOnSum := apply(ms, projections, times);
        concatRows apply(#ms-1, i -> fsOnSum#i - fsOnSum#(i+1)));
    h = gradedSheafBlocks(h, ms);
    K := ker h;
    P := diagramSheaf(X, K, pullback, args);
    inc := inducedMap(source h, K);
    P.cache.pullbackMaps = apply(#ms, i -> (
        F := source args#i;
        leg := projections#i * inc;
        if domains#i =!= module F then leg = inducedMap(module F, domains#i) * leg;
        map(F, P, leg)));
    P))

pushout(SheafMap, SheafMap) := CoherentSheaf => (f, g) -> pushout {f, g}
SheafMap.pushout = cachedSheafDiagram(pushout, source, args -> (
    X := variety first args;
    A := source first args;
    if #args === 1 then (
        B := target first args;
        one := diagramSheaf(X, module B, pushout, args);
        one.cache.pushoutMaps = {map(one, B, id_(module B))};
        return one);
    gs := apply(args, g -> if source g === A then g else g * id_A);
    ms := apply(gs, preferredSheafMatrix);
    if not same apply(ms, source) then (
        d := commonSheafMapCutoff gs;
        ms = apply(gs, g -> sheafMatrixAtCutoff(d, g)));
    ms = diagramMatrices ms;
    codomains := apply(ms, target);
    T := directSum codomains;
    inclusions := diagramSummands(codomains, T, false);
    h := if #ms === 2 then concatRows {ms#0, -ms#1} else (
        gsToSum := apply(inclusions, ms, times);
        concatCols apply(#ms-1, i -> gsToSum#i - gsToSum#(i+1)));
    h = gradedSheafBlocks(h, ms);
    Q := diagramSheaf(X, coker h, pushout, args);
    proj := inducedMap(module Q, target h);
    Q.cache.pushoutMaps = apply(#ms, i -> map(Q, target args#i, proj * inclusions#i));
    Q))

trans := (C,v) -> (
    -- TODO: should C_[0] (or C_[0,0], etc.) always work, even if the object isn't a direct sum?
    if 1 == #components C then error "expected a direct sum of coherent sheaves";
    w := toList v;
    if C.cache.?indexComponents then (
	Ci := C.cache.indexComponents;
	apply(w, i -> if Ci#?i then Ci#i else error "expected an index of a component of the direct sum"))
    else try C.cache.components_w then v else error "expected an index of a component of the direct sum")

sheafComponentBlocks := (F, v) -> (
    indices := toList trans(F, v);
    summands := components F;
    if #indices == 0 then return (sheaf(variety F, (ring variety F)^0), {});
    starts := prepend(0, accumulate(plus, 0, apply(summands, numgens)));
    blocks := apply(#summands, j -> starts#j .. (starts#(j+1)-1));
    (directSum summands_indices, flatten apply(indices, j -> toList blocks#j)))

CoherentSheaf _ Array := SheafMap => (F, v) -> (
    (G, cols) := sheafComponentBlocks(F, v);
    M := module F;
    map(F, G, map(M, module G, (cover M)_cols)))

CoherentSheaf ^ Array := SheafMap => (F, v) -> (
    (G, rows) := sheafComponentBlocks(F, v);
    M := module F;
    map(G, F, map(module G, M, (cover M)^rows)))

-----------------------------------------------------------------------------
-- Common maps and complexes of sheaves
-----------------------------------------------------------------------------

end--

-- TODO: Beilinson resolution of the diagonal for PP^n

eulerSequence = method()
-- TODO: should return a complex of sheaves
eulerSequence ProjectiveVariety := Complex => X -> (
    -- Given a projective variety X \subset PP^n, returns the two maps
    -- 0 <-- OO_X^1 <-- OO_X^(n+1)(-1) <-- Omega_PP^n|X <-- 0
    complex { sheaf_X vars(S := ring X), sheaf_X inducedMap(source vars S, ker vars S) })

cotangentSurjection = method()
cotangentSurjection ProjectiveVariety := SheafMap => (cacheValue symbol cotangentSurjection) (X -> (
    -- Given a projective variety X \subset PP^n,
    -- returns the surjection Omega_P^n|X -> Omega_X
    C := eulerSequence X;
    OmegaX := cotangentSheaf(X, MinimalGenerators => false);
    OmegaPX := C_2;
    if gens module OmegaX != gens module OmegaPX then error "different generators";
    p := (sheaf inducedMap(coker relations module OmegaX, ambient module OmegaX)) * inducedMap(ambient OmegaPX, OmegaPX);
    inducedMap(image p, source p)))

cotangentSequence = method();
cotangentSequence ProjectiveVariety := Complex => X -> (
    p := cotangentSurjection X;
    i := inducedMap(source p, ker p);
    complex {p, i}
    )

embeddedToAbstract = method()
embeddedToAbstract(ProjectiveVariety) := Matrix => (cacheValue symbol embeddedToAbstract) (X -> (
     g := dual cotangentSurjection X;
     h := inducedMap(coker g, target g);
     connectingExtMap(0, OO_X^1, h, LengthLimit=>2)))

idealSheafSequence = method()
idealSheafSequence ProjectiveVariety := Complex => X -> (
    -- Given a projective variety X \subset PP^n, returns the sequence
    -- 0 -> I_X -> OO_P -> OO_P/I_X -> 0
    IX := idealSheaf(X);
    i := inducedMap(ambient IX, IX);
    p := inducedMap(coker i, ambient IX);
    complex {p, i}
    )

-----------------------------------------------------------------------------
-- Development
-----------------------------------------------------------------------------

end--

uninstallPackage "Varieties"
restart
debug needsPackage "Varieties"
check Varieties


S = QQ[x_1..x_3];
X = Proj S;
phi1 = vars S
G = sheaf target phi1
F = sheaf source phi1
shphi = map(G,F,phi1)
peek shphi
assert(source shphi === OO_X^3(-1))
assert(target shphi === OO_X^1)
assert(shphi.degree ===1)

S = QQ[x_1..x_3];
X = Proj S;
phi = vars S;
psi = (transpose phi)**S^{1:-2}
shphi = sheaf(phi)
assert(matrix entries shphi.map == matrix {{x_1, x_2, x_3}})
shpsi = sheaf(psi)
shphi*shpsi
shphi3 = sheaf(phi,3)
shphi3*shpsi
phii = matrix oo
eta = inducedMap(truncate(2,source phii),truncate(3,source phii))
shphi**shpsi --this output seems to be a problem: should probably truncate
             --to a common degree, first
sheafHom(shphi,OO_X^3) --this looks like the correct output
-- TODO: this fails for Mahrud
mapOnExt(1,OO_X^1,shphi**OO_X(-3))
hphi = prune mapOnExt(2,OO_X^1,shphi**OO_X(-3)) --I think this is correct actually
target hphi
source hphi
