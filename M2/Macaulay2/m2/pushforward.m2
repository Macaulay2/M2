-- Copyright 1996 Michael E. Stillman
-- TODO: adjust PushForward.m2 package to add a strategy
-- TODO: lift(M, S) should call pushForward in some cases

needs "basis.m2"
needs "modules.m2"
needs "ringmap.m2"

-----------------------------------------------------------------------------
-- Local variables
-----------------------------------------------------------------------------

algorithms := new MutableHashTable from {}

-----------------------------------------------------------------------------
-- Local utilities
-----------------------------------------------------------------------------

inf := t -> if t === infinity then -1 else t

-----------------------------------------------------------------------------
-- helpers for pushForward
-----------------------------------------------------------------------------

-- valid values are (a) {J,cleanup code}   -- J is the aux matrix and the code to derive
--						the answer is the 2nd element.
--               or (b) {answer}           -- answer is a matrix

--subringOptions := mergeOptions(options gb, Strategy => , UseHilbertFunction => true

-----------------------------------------------------------------------------
-- pushForward
-----------------------------------------------------------------------------

pushForward = method (
    Options => {
	MonomialOrder         => Eliminate, -- default is an elimination order
	UseHilbertFunction    => true,      -- if possible
	StopBeforeComputation => false,
	DegreeLimit           => {},
	PairLimit             => infinity,
	Strategy              => null,      -- use the best choice, used to be NonLinear
	-- unused options:
	-- BasisElementLimit         => infinity,  -- number of generators of GB in the subring
	-- StopWithMinimalGenerators => false      -- determine the minimal generators of the subring
	}
    )

-- keys:
PushforwardContext = new SelfInitializingType of Context
PushforwardContext.synonym = "pushforward context"

new PushforwardContext from RingMap := (C, f) -> PushforwardContext{f}

-- keys:
PushforwardComputation = new Type of Computation
PushforwardComputation.synonym = "pushforward computation"

-- TODO:
new PushforwardComputation from Sequence := (C, S) -> new PushforwardComputation from {
    MonomialOrder         => Eliminate, -- default is an elimination order
    UseHilbertFunction    => true,      -- if possible
    StopBeforeComputation => false,
    DegreeLimit           => {},
    PairLimit             => infinity,
    Result                => null}

isComputationDone PushforwardComputation := Boolean => options pushForward >> opts -> container -> (
    -- MES: There is NO way to check this yet!!
    instance(container.Result, Module)
    and ( opts.StopBeforeComputation == container.StopBeforeComputation or not container.StopBeforeComputation )
    and opts.DegreeLimit <= container.DegreeLimit
    and opts.PairLimit   <= container.PairLimit)

updateComputation(PushforwardComputation, Module) := Module => options pushForward >> opts -> (container, result) -> (
    container.StopBeforeComputation =
	 opts.StopBeforeComputation;
    container.DegreeLimit = opts.DegreeLimit;
    container.PairLimit   = opts.PairLimit;
    container.Result      = result)

-----------------------------------------------------------------------------

pushForward(RingMap, Module) := Module => opts -> (f, M) -> (
    R := ring M;
    strategy := opts.Strategy;

    -- error checking
    if target f =!= R then error "expected module over the target of the ring map";

    -- this logic runs the strategies in order, or the specified strategy
    computation := (opts, container) -> (
	runHooks((pushForward, RingMap, Module), (opts, f, M), Strategy => strategy));

    -- this is the logic for caching partial pushforward computations. M.cache contains an option:
    --   PushforwardContext{} => PushforwardComputation{ Result, ... }
    container := fetchComputation(PushforwardComputation, M, (f, M), new PushforwardContext from f);

    -- the actual computation of the pushforward occurs here
    C := (cacheComputation(opts, container)) computation;

    if C =!= null then C else if strategy === null
    then error("no applicable strategy for computing pushforward")
    else error("assumptions for pushForward strategy ", toString strategy, " are not met"))

-----------------------------------------------------------------------------
-- strategies for pushForward
-----------------------------------------------------------------------------

ordertab := new HashTable from {
    Eliminate    => (nR, nS) -> Eliminate nR,
    ProductOrder => (nR, nS) -> ProductOrder{nR, nS},
    Lex          => (nR, nS) -> Lex,
}

monomialOrderFromOpts = (opts) -> (
    monorder := opts.MonomialOrder;
    monorder = if ordertab#?monorder then ordertab#monorder
    else error("pushForward: MonomialOrder option expected one of ", demark_", " \\ toString \ keys ordertab)
)

-- a splitting of f.cache.DegreeMap to use as a DegreeMap when constructing the
-- projection from graphRing f to source f.
makeSectionForDegreeMap = (f) -> (
    -- if there are no degrees on the source then giving everything the empty degree is a section
    if degreeLength source f === 0 then return d -> {};

    G := degreeGroup source f;
    -- the linear map that f induces on DegreeGroups as a matrix
    M := transpose matrix apply(entries G_{0..numgens G - 1}, f.cache.DegreeMap);

    -- if M is not injective then we cannot produce a section
    if (kernel M != 0) then return null;

    D := image M;
    (d) -> (
        -- d' is the element of degreeGroup target f corresponding to d
        d' := matrix transpose {d};
        -- get coefficients for d' against generators for G \isom D.
        -- this produces mild nonsense if d' is not in D but that doesn't matter
        -- since we only apply the resulting projecting to image f.
        flatten entries(d' // inducedMap(ambient D, D) // coverMap D)
    )
)

pushNonLinear := (opts, f0, M) -> (
    -- given f: R --> S, and M an S-module, finite over R,
    -- returns R-presentation matrix for the pushforward of M
    -- written by Mike Stillman and David Eisenbud

    -- first flatten source and target of f so that this computation works for towers.
    -- note this forces us to unflatten the return value when we are done.
    (R, phiR) := flattenRing target f0;
    (S, phiS) := flattenRing source f0;
    m := phiR presentation M;
    f := phiR * f0 * phiS^-1;

    -- making sure that homogeneity isn't broken
    if isHomogeneous M  then assert isHomogeneous m;
    if isHomogeneous f0 then assert isHomogeneous f;

    ishgs := all({f, m}, isHomogeneous);

    s := numgens S;
    r := numgens R;
    monorder := (monomialOrderFromOpts opts)(r, s);

    J := graphIdeal(f, MonomialOrder => monorder, VariableBaseName => local X);
    G := ring J;

    xvars := map(G, R, submatrix(vars G, toList(0..r - 1)));
    m1 := if isCommutative G then presentation (cokernel xvars m  **  cokernel generators J)
        else (
            -- in non-commutative case do this construction without tensor products
            -- tensor is more finicky in non-commutative case and indeed its impl relies on pushforward framework
            xvarsm := xvars m;
            N := target xvarsm;
            ns := N_{0..numgens N - 1};
            if J == 0 then xvarsm else xvarsm | matrix {for j in J_* list j * ns}
        );

    if opts.UseHilbertFunction and ishgs then (
	-- compare with kernel RingMap
	hf := poincare cokernel m;
	T := degreesRing G;
	hf = hf * product(degrees source generators J, d -> 1 - T_d);
	-- cache poincare
	poincare cokernel m1 = hf
    );

    g := gb(m1,
	StopBeforeComputation => opts.StopBeforeComputation,
	DegreeLimit           => opts.DegreeLimit,
	PairLimit             => opts.PairLimit
    );

    mapback := if (mapbackdeg := makeSectionForDegreeMap(f)) =!= null then
        -- use good degree map on the projection if possible
        map(S, G, map(S^1, S^r, 0) | vars S, DegreeMap => mapbackdeg)
    else
        map(S, G, map(S^1, S^r, 0) | vars S);

    result := phiS^-1 mapback selectInSubring(if r > 0 then 1 else 0, generators g);
    -- MES: check if the monomial order restricts to R.  If so, then do `` forceGB result ''
    result
)

-*
pushLinear := opts -> (f,M) -> (
    -- assumptions here:
    -- (a) f is homogeneous linear, and the linear forms are independent
    --
    -- First bring M over to a ring with an elimination order, which eliminates
    -- the variables 'not in' f.
    m := presentation M;
    R := target f;
    S := source f;
    Rbase := ring m;
    fmat := lift(f.matrix,Rbase);
    n := numgens source f.matrix;
    n1 := numgens R - n;
    k := coefficientRing Rbase;
    X := local X;
    N := monoid [VariableBaseName => X, Variables => numgens R, MonomialOrder => Eliminate n1];
    R1 := k N;
    (Fto,Ffrom) := newCoordinateSystem(R1, fmat);
    m1 := Fto m;
    m1 = presentation (cokernel m1 ** cokernel Fto presentation R);
    if isHomogeneous f and isHomogeneous m then (
        hf := poincare cokernel m;
        T := (ring hf)_0;
        poincare cokernel m1 = hf;
        );
    gbopts := applyPairs(gbDefaults, (k,v) -> if opts#?k and k =!= Strategy then (k,opts#k) else (k,v));
    g := selectInSubring(1, generators gb(m1,gbopts));
    -- now map the answer back to S = source f.
    mapback := map(S, R1, map(S^1, S^n1, 0) | submatrix(vars S, {0..n-1}));
    mapback g
    )
*-

-- Note: for now, the strategies must return a RawMatrix
algorithms#(pushForward, RingMap, Module) = new MutableHashTable from {
    Default => (opts, f, M) -> (
	if not isHomogeneous f
	or not isHomogeneous M
	then return null;
	M = cokernel presentation M;
	M1 := M / ideal f.matrix;
	M2 := subquotient(matrix basis M1, relations M);
	cokernel pushNonLinear(opts, f, M2)),

    -- By Justin Chen, see https://github.com/Macaulay2/M2/issues/1522
    Quotient => (opts, f, M) -> (
	(R, S) := (f.target, f.source);
	-- R & S should be over the same ambient polynomial ring
	if ring presentation R =!= ring presentation S
	or not isMember(S, R.baseRings) -- TODO: remove when https://github.com/Macaulay2/M2/issues/2103 if fixed
	then return null;
	ringRel := presentation R ** S;
	liftRingRel := id_(lift(ambient M, S)) ** ringRel;
	-- TODO: make trimming optional?
	trim subquotient(
	    lift(generators M, S),
	    lift(relations M, S) | liftRingRel)),
    }

-- Installing hooks for pushForward
scan({Default, Quotient}, strategy ->
    addHook(key := (pushForward, RingMap, Module), algorithms#key#strategy, Strategy => strategy))

-----------------------------------------------------------------------------
-- kernel
-----------------------------------------------------------------------------

addHook((kernel, Matrix), Strategy => "PushForward",
    (opts, m) -> if m.?RingMap then (
	N := source m;
	P := target m;
	f := m.RingMap;
	M := coimage map(target m, f ** source m, raw m);
	image pushNonLinear(options pushForward, f, M)))

-----------------------------------------------------------------------------

-- pushforward the module to PP^n via S/I <-- S
-- this is used for instance before computing pdim
-- or regularity of a module over a quotient ring.
-- cf. https://github.com/Macaulay2/M2/issues/3321
-- and https://github.com/Macaulay2/M2/issues/3656
-- TODO: can we lift generators and relations and avoid presentation?
liftModule   = M -> (
    if instance(ring M, PolynomialRing) then M
    else cokernel liftMorphism presentation M)
liftMorphism = f -> f.cache#"liftMorphism" ??= (
    if instance(ring f, PolynomialRing) then return f;
    g := presentation ring f;
    S := ring g;
    -- TODO: sometimes lifting to ring g is enough, how can we detect this?
    -- TODO: why doesn't lift(f, ring g) do this automatically?
    map(target f ** S, source f ** S, lift(cover f, S)) ** cokernel g)

-- Local Variables:
-- compile-command: "make -C $M2BUILDDIR/Macaulay2/m2 "
-- End:
