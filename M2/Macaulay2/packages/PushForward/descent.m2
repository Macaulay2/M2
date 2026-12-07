-- verify that the descent data rho is well defined
verifyDescentData = (rho) -> rho.cache.verifyDescentData ??= (
    -- rho is a map from pushFwd(f) -> End(M)
    -- where f: S -> R is a RingMap and M is an S-module
    -- verify that the map defines an S-algebra homomorphism
    gs := first entries pushFwdGens source rho;
    EndM := target rho;
    M := target homomorphism EndM_0;

    composeEnd := compose(M, M, M);
    for i from 0 to #gs-1 do for j from i + 1 to #gs-1 do (
        x := rho * pushforward(source rho, gs_i);
        y := rho * pushforward(source rho, gs_j);
        xy := rho * pushforward(source rho, gs_i * gs_j);
        xy' := composeEnd * (y ** x);
        -- sometimes the zero matrix is not equal to itself :/
        if xy != xy' and (xy != 0 or xy' != 0) then (
            print "descent data does not define an algebra map";
            return false;
        )
    );
    true
)
needsPackage "CanonicalMaps";

-- make an R-form for the descent data (M, rho)
-- M: S-module
-- rho: S-algebra homomorphism pushFwd(f, R^1) -> End_S(M)
-- f (implicit): RingMap S -> R
pushFwd' = (M, rho) -> M.cache#(pushFwd', rho) ??= (
    -- let f: S -> R be a ring map
    -- M an S-module
    -- rho: pushFwd(f, R^1) -> End(M) a map of S-modules coming from an S-algebra homomorphism R -> End(M)
    if not verifyDescentData rho then error "argument should be an algebra map R -> End M";
    -- todo: validate that f is a pure ring extension  which is needed for correctness of this construction.
    fR := source rho;
    f := pushFwdRingMap fR;
    M' := f ** M;
    gensM' := coverMap(M') * gens M';
    relsR := matrix {for r in R_* list r ** gensM' - (f ** homomorphism (rho * pushforward(fR, r))) * gensM'};
    -- this needs to be functorial
    spl := splitProjection f;
    cokermap := cokernelMap relsR;
    result := target cokermap;
    tomap := (x) -> (
        if instance(x, Vector) then x = matrix x;
        cokermap * (f ** matrix x)
    );
    frommap := (y) -> (
        if instance(y, Vector) then y = matrix y;
        y' := y // cokermap;
        x' := matrix for a in flatten entries y' list {spl * pushforward(f, a)};
        map(M, source x', x')
    );
    -- not sure what interface to use here but these ought to be the maps that go back and forth between M and it's R-form produced here
    -- these are mirror images of the maps produced by pushFwd that feed into pushforward and pushforward' framework.
    result.cache.tomap = tomap;
    result.cache.frommap = frommap;
    result.cache.cokermap = cokermap;
    result
)

getActionOnHom = (r, H) -> (
    -*
    H: module of the form H = Hom(f, M, N)
    M: must be an S-bimodule
    f: S -> R ring hom
    r: element of R
    computes the homomorphism of R-modules which is h -> (m -> h(m*r))
      i.e. the left R-module structure on H
    *-
    f := pushFwdHomRingMap H;
    M := pushFwdHomSource H;
    N := pushFwdHomTarget H;
    imgs' := for i from 0 to numgens H - 1 list (
        precomposed := map(N, M, (homomorphism H_{i}) * rightmultiply(M_{0..numgens M - 1}, r));
        homomorphism'(f, precomposed)
    );
    result := map(H, H, matrix {imgs'});
    if not isWellDefined result then print "hom action not well defined";
    result
);

homdescentdata = H -> H.cache.descentdata ??= (
    -- H = Hom(f, M, N)
    f := pushFwdHomRingMap H;
    fR := pushFwd(f);
    rho := map(End H, fR, matrix {for r in first entries pushFwdGens fR list homomorphism' getActionOnHom(r, H)});

    if not isWellDefined rho then print "descent data is not a well defined module homomorphism";
    rho
)

-- given a ring map f: S -> R that includes S^1 as an R-module direct summand of pushFwd(f, R^1)
-- return the associated projection map from pushFwd(f, R^1) -> S^1
splitProjection = (f) -> (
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

-------------------
end
-------------------

-- dodgejoel setup for testing hom with various modules over skew rings
R = kk[a..d, SkewCommutative => true];
f = pullbackDegrees map(R, kk);
g = centerMap R;

ideals = {
    ideal {a*c, b + d},
    ideal {a + b, c*d},
    -- ideal {a*b*c, b*d}, -- tends to produce interesting failures
    -- ideal {b*c + d},
    -- ideal {a*b + d},
    -- ideal {a*b, a + b}, -- this and the next one interact badly somehow. hom out of {a + bc, d} into {ab, a+b} is messed up with the descent things!
    -- core hom too small! a non-homogenous bimodule! this causes issues with the descent procedure as well!
    -- ideal {a + b*c, d},
    -- ideal {2*a*c, 3*b*c, 4*a*d},
};

-- compact here to make it trivial to comment out lines in the above list as you like without worrying about trailing comma
compact = (xs) -> select(xs, x -> x =!= null);
modules = flatten apply(compact ideals, i -> {module i, (module R) / i});
modules = append(modules, module R);
testdata = select(modules, isBimodule) ** modules;

{M, N} = testdata_8;
print("total", #testdata)
homstest = for i from 0 to #testdata - 1 list (
    print i;
    {M, N} = testdata_i;
    {t, X} = timing (
        H = Hom(f, M, N);
        rho = homdescentdata H;
        pushFwd'(H, rho)
    );

    -- empirically doing this over center sometimes takes orders of magnitude more than using kk
    -- although in other cases they are comparable in speed and the center can even be a little faster.
    {t', X'} = timing (
        H' = Hom(g, M, N);
        rho' = homdescentdata H';
        pushFwd'(H', rho')
    );
    {M, N, trim prune X, trim prune X', t, t'}
);

print("total", #testdata)
results = for i from 0 to #testdata -1 list (
    {M, N} = testdata_i;
    H = Hom(f, M, N);
    rho = homdescentdata H;
    H' = pushFwd'(H, rho);
    X = prune pushFwd(f, H');
    Y = prune H;
    try(if isHomogeneous M and isHomogeneous N then assert(sort degrees X == sort degrees Y) else assert(rank X == rank Y)) else print i;
);