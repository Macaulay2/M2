-- verify that some descent data is well defined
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
        if xy != xy' and (xy != 0 or xy' != 0) then return false;
    );
    true
)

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
    gensM' := gens M';
    relsR := matrix {for r in R_* list r ** gensM' - (f ** homomorphism (rho * pushforward(fR, r))) * gensM'};
    -- this needs to be functorial
    coker relsR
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
        precomposed := map(N, M, (homomorphism H_{i})* rightmultiply(M_{0..numgens M - 1}, r));
        homomorphism'(f, precomposed)
    );
    map(H, H, matrix {imgs'})
);

homdescentdata = H -> (
    -- H = Hom(f, M, N)
    f := pushFwdHomRingMap H;
    fR := pushFwd(f);
    map(End H, fR, matrix {for r in first entries pushFwdGens fR list homomorphism' getActionOnHom(r, H)})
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
    ideal {a*b, a + b},
    -- core hom too small! a non-homogenous bimodule! this causes issues with the descent procedure as well!
    -- ideal {a + b*c, d},
    ideal {2*a*c, 3*b*c, 4*a*d},
};

-- compact here to make it trivial to comment out lines in the above list as you like without worrying about trailing comma
compact = (xs) -> select(xs, x -> x =!= null);
modules = flatten apply(compact ideals, i -> {module i, (module R) / i});
-- modules = append(modules, module R);
testdata = select(modules, isBimodule) ** modules;

{M, N} = testdata_10
H = Hom(f, M, N);
rho = homdescentdata H;
H' = pushFwd'(H, rho);

-- degree sequences are different but these two at least are very obviously isomorphic after a reordering generators
prune pushFwd(f, H')
prune H

print("total", #testdata)
results = for i from 0 to #testdata -1 list (
    print i;
    {M, N} = testdata_i;
    H = Hom(f, M, N);
    rho = homdescentdata H;
    H' = pushFwd'(H, rho);
    X = prune pushFwd(f, H');
    Y = prune H;
    if isHomogeneous H then assert(sort degrees X == sort degrees Y) else assert(rank X == rank Y);
);