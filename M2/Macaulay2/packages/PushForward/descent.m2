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
    relsR := matrix {for r in R_* list r ** gensM' - (f ** M.cache.descentdata(r)) * gensM'};
    cokermap := cokernelMap relsR;
    result := target cokermap;

    descend' := (x) -> cokermap * (f ** matrix x);

    spl := splitProjection f;
    descend := (y) -> (
        y' := y // cokermap;
        x' := matrix for a in flatten entries y' list {spl * pushforward(f, a)};
        map(M, source x', x')
    );

    result.cache.descend' = descend';
    result.cache.descend = descend;
    installTrimHook(result, t -> (t.cache.descend = descend; t.cache.descend' = descend'));
    result
)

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

-------------------
end
-------------------

-- dodgejoel setup for testing hom with various modules over skew rings
R = kk[a..d, SkewCommutative => true];
f = pullbackDegrees map(R, kk);

ideals = {
    ideal {a*c, b + d},
    ideal {a + b, c*d},
    ideal {a*b*c, b*d}, -- tends to produce interesting failures
    ideal {b*c + d},
    ideal {a*b + d},
    ideal {a*b, a + b}, -- this and the next one interact badly somehow. hom out of {a + bc, d} into {ab, a+b} is messed up with the descent things!
    -- core hom too small! a non-homogenous bimodule! this causes issues with the descent procedure as well!
    ideal {a + b*c, d},
    ideal {2*a*c, 3*b*c, 4*a*d},
};

-- compact here to make it trivial to comment out lines in the above list as you like without worrying about trailing comma
compact = (xs) -> select(xs, x -> x =!= null);
modules = flatten apply(compact ideals, i -> {module i, (module R) / i});
modules = append(modules, module R);
testdata = select(modules, isBimodule) ** modules;

verifyHom = (h) -> (
    h' := homomorphism h;
    try(inducedMap(target h', source h', h', Verify => true)) then true else false
);
verifyHoms = (H) -> (all(H_*, verifyHom));

{M, N} = testdata_8;
print("total", #testdata)
homstest = for i from 0 to #testdata - 1 list (
    print i;
    {M, N} = testdata_i;
    {t, H} = timing Hom(M, N);
    {M, N, trim prune H, t, verifyHoms H}
);