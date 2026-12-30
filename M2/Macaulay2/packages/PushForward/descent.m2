-- verify that the descent data on M exists and is well defined
verifyDescentData = (M, f) -> M.cache.verifyDescentData ??= (
    if not M.cache.?descentdata then error "module has no descent data";
    d := M.cache.descentdata;
    R := target f;
    scan(R_* ** R_*, (r, s) -> if d(r*s) != d(r) * d(s) then error "descent data does not define an algebra map");
)

-- make an R-form for the module M which has descent data for f stored in it's cache
pushFwd' = method()
pushFwd'(Module, RingMap) := Module => (M, f) -> M.cache#(pushFwd', f) ??= (
    verifyDescentData(M, f);
    R := target f;
    M' := f ** M;
    gensM' := coverMap(M') * gens M';
    relsR := matrix {for r in R_* list r * gensM' - (f ** M.cache.descentdata(r)) * gensM'};
    cokermap := cokernelMap relsR;
    result := target cokermap;

    descend' := (x) -> cokermap * (f ** x);

    spl := splitProjection f;
    descend := (y) -> (
        y' := (super y) // cokermap;
        x' := matrix for row in entries y' list for a in row list spl * pushforward(f, a);
        map(M, source x', x')
    );

    result.cache.descend' = descend';
    result.cache.descend = descend;
    result
)
registerTrimSafeCacheKeys({symbol descend, symbol descend'})

-- given a ring map f: S -> R that includes S^1 as an R-module direct summand of pushFwd(f, R^1)
-- return the associated projection map from pushFwd(f, R^1) -> S^1
splitProjection = (f) -> f.cache.splitProjection ??= (
    {S, R} := {source f, target f};
    fR := pushFwd(f, module target f);
    D := image pushforward(fR, 1_R);
    F := inducedMap(fR, D);
    -- can configure number of tries here
    -- is there some way to apriori verify that this will succeed / fail?
    for i from 0 to 5 do (
        G' := homomorphism random Hom(fR, D);
        G := try((G'*F)^-1 * G');
        if G =!= null and isWellDefined G and G*F == id_D then return G
    );
    error "cannot find splitting map";
)

-- for raising and lowering elements between a module and it's pushFwd' form
descend = method()
descend(Vector) := Matrix => v -> descend matrix v
descend(Matrix) := Matrix => m -> (
    M := target m;
    if not M.cache.?descend then error "no descent methods installed for this module";
    M.cache.descend m
)

descend' = method()
descend'(Module, Vector) := Matrix => (M, v) -> descend'(M, matrix v)
descend'(Module, Matrix) := Matrix => (M, m) -> (
    if not M.cache.?descend' then error "no descent methods installed for this module";
    M.cache.descend' m
)

tensorAux = method()
tensorAux(RingMap, Module, Module) := Module => (f, M, N) -> (
    R := ring M;
    M' := pushFwd(f, M);
    ms := pushFwdGens M';
    N' := pushFwd(f, N);
    ns := pushFwdGens N';
    tensorRels := for r in R_* list pushforward(M', rightmultiply(ms, r)) ** N' - M' ** pushforward(N', r*ns);
    cokermap := cokernelMap map(M' ** N', , matrix {tensorRels});
    T := target cokermap;

    T.cache.descentdata = (r) -> (
        r' := map(M', M', pushforward(M', r * ms));
        map(T, T, r' ** N')
    );
    T
)


-- these are the methods for computing tensor products over skew-rings that I
-- would LIKE to integrate into ** as in the commented out addHooks.
-- tensor products are such a ubiquitous low-level construction though that this
-- is delicate and my initial attempts to do so were unsuccessful.
skewtensor = method()
-- addHook((tensor, Module, Module), Strategy => SkewCommutative, (opts, M, N) -> (
skewtensor(Module, Module) := Module => (M, N) -> (
    R := ring M;
    if not isSkewCommutative R then return null;
    -- if M == module R then return null;
    -- if isFreeModule M then return null;
    if not isBimodule M then error "tensor(M, N): requires M to be a bimodule";
    -- if N == module R then return null;
    -- if isFreeModule N then return null;

    f := flatCenterMap R;
    T := tensorAux(f, M, N);
    T' := trim pushFwd'(T, f);
    T'
)

-- addHook((tensor, Matrix, Matrix), Strategy => SkewCommutative, (opts, F, G) -> (
skewtensor(Matrix, Matrix) := Matrix => (F, G) -> (
    R := ring F;
    if not isSkewCommutative R then return null;
    -- if F == id_(module R) then return G;
    -- if G == id_(module R) then return F;

    fromModule := tensor(source F, source G);
    toModule := tensor(target F, target G);

    -- this handles one case where this module fails to support the descend protocol but maybe not the only one?
    if F == 0 or G == 0 then return map(toModule, fromModule, 0);

    fromModule' := target descend 0_fromModule;
    toModule' := target descend 0_toModule;

    f := flatCenterMap ring F;
    indF := map(toModule', fromModule', (pushFwd(f, F) ** pushFwd(f, G)));
    fromGens := fromModule_{0..numgens fromModule - 1};
    imgs := matrix descend'(toModule, indF * (descend fromGens));
    map(toModule, fromModule, last coefficients(imgs, Monomials => gens toModule))
)
skewtensor(Matrix, Module) := Matrix => (F, N) -> skewtensor(F, id_N)
skewtensor(Module, Matrix) := Matrix => (M, G) -> skewtensor(id_M, G)

-------------------
end
-------------------

-- dodgejoel setup for testing hom with various modules over skew rings

verifyHom = (h) -> (
    h' := homomorphism h;
    try(inducedMap(target h', source h', h', Verify => true)) then true else false
);
verifyHoms = (H) -> (all(H_*, verifyHom));

checkIsomorphic = (f, M, N) -> (
    if isBimodule M then for i from 0 to 5 do if isIsomorphism homomorphism random Hom(M, N) then return true;
    if not isBimodule M then for i from 0 to 5 do if isIsomorphism homomorphism random Hom(f, M, N) then return true;
    false
);

R = kk[a..d, SkewCommutative => true];
f = pullbackDegrees map(R, kk);
needsPackage "CanonicalMaps";

ideals = {
    ideal {a*c, b + d},
    ideal {a + b, c*d},
    ideal {a*b*c, b*d}, -- tends to produce interesting failures
    ideal {b*c + d},
    ideal {a*b + d},
    ideal {a*b, a + b}, -- this and the next one interact badly somehow. hom out of {a + bc, d} into {ab, a+b} is messed up with the descent things!
    -- core hom too small! a non-homogenous bimodule! this causes issues with the descent procedure as well!
    -- ideal {a + b*c, d},
    -- ideal {2*a*c, 3*b*c, 4*a*d},
};

-- compact here to make it trivial to comment out lines in the above list as you like without worrying about trailing comma
compact = (xs) -> select(xs, x -> x =!= null);
modules = flatten apply(compact ideals, i -> {module i, (module R) / image generators i});
modules = append(modules, module R);
testdata = select(modules, isBimodule) ** modules;
{M, N} = testdata_5;
H = Hom(M, N);
verifyHoms H
T = M ** N;
pushFwd(f, H)
pushFwd(f, T)

{M, N} = testdata_5;
K = modules_8;
F = homomorphism random Hom(M, N);