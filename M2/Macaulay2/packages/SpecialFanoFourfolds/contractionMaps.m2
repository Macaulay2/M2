
------------------------------------------------------------------------
-------------- Exceptional curves on U and contraction maps ------------
------------------------------------------------------------------------

exceptionalCurves = method(Options => {Verbose => false, Strategy => null, "NumberLines" => infinity});

exceptionalCurves HodgeSpecialFourfold := o -> X -> (
    NumLines := o#"NumberLines";
    if NumLines =!= infinity then if not(instance(NumLines,ZZ) and NumLines >= 0) then error "option NumberLines expects a nonnegative integer";
    if NumLines === infinity then (
        if member(recognize X,{"planeInPP7", "quarticScrollSurface", "oneNodalSepticDelPezzoSurfaceC26", "FarkasVerra", "K3 surface of genus 8 with class (9,5)", "6NodalOcticSrollC38", "GM-V1-26", "gushel26''", "surf-5-6-2-nodal", "surf-4-3-1-external", "surf-7-1-9"}) then NumLines = 0;
        if member(recognize X,{"surf-5-7-0-1", "GM-V1-24", "GM-V1-4", "mukai26''", "hyperplane section of a conic bundle over PP2"}) then NumLines = 1;
        if recognize X === "tau-quadric" then NumLines = 2;
        if recognize X === "GM-V1-31" then NumLines = 4;
        if member(recognize X,{"quinticDelPezzoSurface", "C42"}) then NumLines = 5;
        if recognize X === "C38Coble" then NumLines = 10;
    );
    a := degreeHypersurface X;
    if o.Verbose then << "-- computing the Fano map μ from " << (if codim ambientFivefold X > 0 then "the fivefold in PP^"|toString(dim ambient X) else "PP^5") << endl;
    mu := fanoMap X;
    e := (map mu).cache#"multiplicityFanoMap";
    if o.Verbose then << "-- computed the map μ from " << (if codim ambientFivefold X > 0 then "the fivefold in PP^"|toString(dim ambient X) else "PP^5") << " to PP^" <<(numgens ambient target mu -1) << " defined by the hypersurfaces" << endl;
    if o.Verbose then << "-- of degree " << a*e-1 << " with points of multiplicity " << e << " along the surface S of degree " << degree surface X << " and genus " << sectionalGenus surface X << endl << flush;
    if o.Verbose then << endl << "-- computing the surface U corresponding to the fourfold X" << endl;
    U := surfaceDeterminingInverseOfFanoMap(X,Verbose=>o.Verbose,Strategy=>o.Strategy);
    if U.cache#?"exceptionalCurves" then return U.cache#"exceptionalCurves";
    if o.Verbose then << endl << "-- computing the surface U' corresponding to another fourfold X'" << endl;
    X' := random X;
    U' := surfaceDeterminingInverseOfFanoMap(X',Verbose=>o.Verbose,Strategy=>o.Strategy);
    if dim(U*U') <= 0 then (
        if o.Verbose then (
            << "-- U ∩ U' contains no (exceptional) curves" << endl;
        );
        return U.cache#"exceptionalCurves" = ((0_U)%U,(0_U)%U);
    );
    if dim(U*U') > 1 then (
        if o.Verbose then (
            if not isStandardK3surface U then (
                << "-- warning: dim(U ∩ U') = 2: 'associatedK3surface' may not complete as expected." << endl;
            ) else (
                << "-- obtained dim(U ∩ U') = 2" << endl;
            );
        );
        return U.cache#"exceptionalCurves" = ((0_U)%U,(0_U)%U);
    );
    if o.Verbose then << endl;
    local LL; local L;
    if instance(NumLines,ZZ) and NumLines > 0 and member(recognize X,{"quinticDelPezzoSurface", "tau-quadric"}) then (
        if o.Verbose then << "-- computing the " << NumLines << " exceptional lines as the top components of U ∩ U'" << endl;
        L = interpolateTop(U*U',if recognize X === "tau-quadric" then {2} else {3},Verbose=>o.Verbose,"Deep"=>2);
        if degree(U*U') =!= degree(L) then error "something went wrong";
    ) else if instance(NumLines,ZZ) and NumLines == 1 and recognize X === "mukai26''" then (
        if o.Verbose then << "-- computing the " << NumLines << " exceptional line" << " as one of the top components of U ∩ U'" << endl;
        L = first select(decompose interpolateTop((U*U'),{2},Verbose=>o.Verbose,"Deep"=>2),Cu -> dim Cu == 1 and degree Cu == 1);
    ) else if instance(NumLines,ZZ) and NumLines > 0 then (
        if o.Verbose then << "-- computing the " << NumLines << " exceptional line(s) via the Fano scheme of lines" << endl;
        LL = Fano(1,U*U');
        while not(dim LL == 0 and degree LL == NumLines) do (if o.Verbose then << "-- recomputing Fano scheme of lines" << endl; LL = Fano(1,U*U'));
        L = Fano LL;
        while not(dim L == 1 and degree L == NumLines) do (if o.Verbose then << "-- recomputing variety swept out by lines" << endl; L = Fano LL);
    ) else if NumLines === infinity then (
        if o.Verbose then << "-- computing the exceptional lines via the Fano scheme of lines" << endl;
        LL = Fano(1,U*U');
        L = if dim LL >= 0 then Fano LL else 0_U;
    ) else L = 0_U;
    if not (isSubset(L,U) and isSubset(L,U')) then error "containment of exceptional lines in U and U' failed";
    if degree(U*U') == degree(L) then (
        if o.Verbose then << "-- exceptional curves computed: obtained " << NumLines << " line(s)" << endl;
        return U.cache#"exceptionalCurves" = (L%U,(0_U)%U);
    );
    if degree((U*U')\L) != degree (U*U') - degree L then error "decomposition failed: multiplicity detected in exceptional lines (not currently supported)";
    if o.Verbose then << "-- computing the top components of (U ∩ U')\\{exceptional lines} via interpolation" << endl;
    local C;
    if member(recognize X,{"quarticScrollSurface", "oneNodalSepticDelPezzoSurfaceC26", "FarkasVerra", "C38Coble", "C42", "GM-V1-24", "GM-V1-31", "6NodalOcticSrollC38", "GM-V1-26", "mukai26''"})
    then C = interpolateTop((U*U')\L,{2},Verbose=>o.Verbose,"Deep"=>2)
    else C = interpolateTop(2,(U*U')\L,Verbose=>o.Verbose,"Deep"=>3);
    U.cache#"exceptionalCurves" = (L%U,C%U)
);

exceptionalCurves DoublySpecialCubicFourfold := exceptionalCurves VerraFourfold := o -> X -> (
    fanoRationalMap(X,Verbose=>o.Verbose);
    if o.Verbose then << "-- obtaining surface U corresponding to fourfold X..." << endl;
    U := surfaceDeterminingInverseOfFanoMap(X,Verbose=>o.Verbose,Strategy=>o.Strategy);
    if U.cache#?"exceptionalCurves" then return U.cache#"exceptionalCurves";
    if isExceptionalLinesFastApplicable X then (
        if o.Verbose then << "-- determining exceptional lines on U (fast method)..." << endl;
        fastLinesU := exceptionalLinesFast(X,Verbose=>o.Verbose,Strategy=>o.Strategy);
        return U.cache#"exceptionalCurves" = (fastLinesU,(0_U)%U);
    );
    if o.Verbose then << endl << "-- obtaining surface U' corresponding to another fourfold X'..." << endl;
    X' := random X;
    if ideal X' == ideal X then (
        if o.Verbose then << "-- obtained X == X'" << endl;
        if U.cache#?"special curves on U" then (
            -- Used in cases "DSCF-V1-20" and "DSCF-V1-27"
            SpecialLines := select(U.cache#"special curves on U", D -> degree D == 1);
            SpecialLines = if #SpecialLines == 0 then (0_U)%U else (sum SpecialLines)%U;
            OtherCurves := select(U.cache#"special curves on U", D -> degree D > 1 and isPresumedRationalNormalCurve D);
            OtherCurves = if #OtherCurves == 0 then (0_U)%U else (sum OtherCurves)%U;
            U.cache#"exceptionalCurves" = (SpecialLines,OtherCurves);
            return fixHigherDegreeExceptionalCurvesIfNecessary(X,U,o.Strategy,o.Verbose);
        );
        return U.cache#"exceptionalCurves" = ((0_U)%U,(0_U)%U);
    );
    U' := surfaceDeterminingInverseOfFanoMap(X',Verbose=>o.Verbose,Strategy=>o.Strategy);
    if dim(U*U') <= 0 then (
        if o.Verbose then (
            << "-- U ∩ U' contains no (exceptional) curves" << endl;
        );
        return U.cache#"exceptionalCurves" = ((0_U)%U,(0_U)%U);
    );
    if dim(U*U') > 1 then (
        if o.Verbose then (
            if not isStandardK3surface U then (
                << "-- warning: dim(U ∩ U') = 2: 'polarizedK3surface' may not complete as expected." << endl;
            ) else (
                << "-- obtained dim(U ∩ U') = 2" << endl;
            );
        );
        return U.cache#"exceptionalCurves" = ((0_U)%U,(0_U)%U);
    );
    if o.Verbose then << endl << "-- extracting the 1-dimensional part of the intersection U ∩ U'..." << endl;
    E := interpolateTop(U * U',Verbose=>verbosityInterpolateTop(o.Verbose),cache=>true);
    if o.Verbose then << "-- the result has dimension 1 and degree " << degree E << endl;
    assert(degree E >= 1);
    if o.Verbose then << "-- decomposing U ∩ U' via projection to PP^2..." << endl;
    prToP2 := (legacyRationalMap apply(3, i -> random(1, ring ambient E))) | E;
    Z := projectiveVariety kernel(map toLegacyRationalMap prToP2,SubringLimit=>1);
    if o.Verbose and degree E != degree Z then << "-- degree mismatch in projection to PP^2 (expected " << degree E << ", obtained " << degree Z << ")" << endl;
    Z1 := {}; Z2 := {};
    for D in decompose Z do if dim D == 1 and degree D == 1 then Z1 = append(Z1,D) else Z2 = append(Z2,D);
    if o.Verbose and degree E == degree Z then (
        if #Z2 == 0 and #Z1 == degree Z then (
            << "-- decomposition: only K-rational lines" << endl;
        );
        if degree Z > sum(Z1,degree) + sum(Z2,degree) then << "  -- multiplicity > 1 detected" << endl;
    );
    if #Z1 == 0 then (
        if o.Verbose then << "-- no K-rational lines found in U ∩ U'" << endl;
        if degree E == degree Z and degree Z > sum(Z2,degree) and #Z2 == 1 then E = support E;
        return U.cache#"exceptionalCurves" = ((0_U)%U,E%U);
    );
    if o.Verbose then << "-- computing inverse images of plane lines..." << endl;
    LinesInE := select(apply(Z1, l -> prToP2^* l), D -> dim D >= 1);
    LinesInE = apply(LinesInE, D -> interpolateTop(D,Verbose=>verbosityInterpolateTop(o.Verbose),cache=>true));
    if someExceptionalCurvesKnownToAppearWithMultiplicity X then LinesInE = apply(LinesInE,support);
    if not all(LinesInE, l -> dim l == 1 and degree l == 1) then error "some inverse images of plane lines are not lines";
    if o.Verbose then (
        << "-- number of lines found: " << #LinesInE << endl;
        if degree E == degree Z and #LinesInE < #Z1 then << "  -- some plane lines have inverse images of dimension < 1 (ignored)" << endl;
    );
    L := sum LinesInE;
    L.cache#"Decomposition" = LinesInE;
    if degree E == degree L then (
        U.cache#"exceptionalCurves" = (L%U,(0_U)%U);
        return fixHigherDegreeExceptionalCurvesIfNecessary(X,U,o.Strategy,o.Verbose);
    );
    C := E \ L;
    if degree C != degree E - degree L then error "decomposition failed: multiplicity detected in exceptional lines (not currently supported)";
    if someExceptionalCurvesKnownToAppearWithMultiplicity X then C = C \\ L;
    U.cache#"exceptionalCurves" = (L%U,C%U);
    fixHigherDegreeExceptionalCurvesIfNecessary(X,U,o.Strategy,o.Verbose)
);

someExceptionalCurvesKnownToAppearWithMultiplicity = X -> isFanoMapStandard(X) and member(recognize X,{"DSCF-V1-5", "DSCF-V1-14", "VERRA-V1-10", "VERRA-V1-17", "VERRA-V1-30"});

fixHigherDegreeExceptionalCurvesIfNecessary = (X,U,Str,Verb) -> (
    if isFanoMapStandard X then (
        local L; local C;
        if member(recognize X, {"DSCF-V1-31", "DSCF-V1-34"}) then (
            -- last(U.cache#"exceptionalCurves") determines a conic curve on the surface U'' corresponding to another fourfold X''
            assert(U.cache#?"special curves on U" and #(U.cache#"special curves on U") == 1);
            (L,C) = U.cache#"exceptionalCurves";
            C' := first U.cache#"special curves on U";
            D := C \ C';
            assert(sectionalGenus D == 7 and isPresumedRationalNormalCurve C' and degree C' == 2 and D + C' == C);
            U.cache#"special curves on U" = {D};
            if Verb then << "-- applied refinement to higher-degree exceptional curves" << endl;
            return U.cache#"exceptionalCurves" = (L,C'%U);
        );
        if member(recognize X, {"DSCF-V1-32", "DSCF-V1-37", "DSCF-V1-40", "VERRA-V1-49"}) then (
            -- last(U.cache#"exceptionalCurves") yields a smooth curve which will be used for polarization
            assert(not U.cache#?"special curves on U");
            (L,C) = U.cache#"exceptionalCurves";
            U.cache#"special curves on U" = {C};
            if Verb then << "-- applied refinement to higher-degree exceptional curves" << endl;
            return U.cache#"exceptionalCurves" = (L,(0_U)%U);
        );
        if member(recognize X, {"DSCF-V1-14"}) then (
            -- last(U.cache#"exceptionalCurves") is singular and does not meet in dimension 1 the surface U'' corresponding to another fourfold X''
            (L,C) = U.cache#"exceptionalCurves";
            if Verb then << "-- applied refinement to higher-degree exceptional curves" << endl;
            return U.cache#"exceptionalCurves" = (L,(0_U)%U);
        );
        if recognize X === "DSCF-V1-20" then (
            (L,C) = U.cache#"exceptionalCurves";
            assert(dim L == -1 and dim C == 1 and degree C == 4);
            if Verb then << "  -- computing the Fano scheme of lines for surface U in PP^5..." << endl;
            L = Fano Fano(1,U);
            assert(dim L == 1 and degree L == 3 and isSubset(L,U));
            if Verb then << "-- applied refinement to exceptional curves on U" << endl;
            return U.cache#"exceptionalCurves" = (L%U,C);
        );
        if recognize X === "VERRA-V1-3" then (
            (L,C) = U.cache#"exceptionalCurves";
            Ls := decompose L;
            Zs := select(Ls, l -> all(delete(l,Ls), l' -> dim(l * l') == 0));
            if not(#Ls == 6 and #Zs == 1) then return U.cache#"exceptionalCurves";
            U.cache#"exceptionalCurves" = ((sum delete(first Zs,Ls))%U,C);
            if Verb then << "-- applied refinement to exceptional curves on U" << endl;
            return U.cache#"exceptionalCurves";
        );
        if recognize X === "VERRA-V1-6" then (
            (L,C) = U.cache#"exceptionalCurves";
            if not(degree L == 7 and degree C == 3) then return (L,C);
            U.cache#"exceptionalCurves" = ((L\C)%U, (C\L)%U);
            if Verb then << "-- applied refinement to exceptional curves on U" << endl;
            return U.cache#"exceptionalCurves";
        );
    );
    U.cache#"exceptionalCurves"
);

exceptionalLinesFast = method(Options => {Verbose => true, Strategy => null});
exceptionalLinesFast DoublySpecialCubicFourfold := exceptionalLinesFast VerraFourfold := o -> X -> (
    mu := fanoRationalMap(X,Verbose=>o.Verbose);
    U := surfaceDeterminingInverseOfFanoMap(X,Verbose=>o.Verbose,Strategy=>o.Strategy);
    g := quadricFibration X;
    S := surface X;
    gS := g|S;
    pts := decompose baseLocus inverse gS;
    if not all(pts,isPoint) then error "the base locus of the inverse of the quadric fibration restricted to the surface does not split into points over the coefficient field";
    if o.Verbose then << "  -- number of points in the base locus of (π_P)|S^(-1): " << #pts << endl;
    L := {}; C := {}; D := {};
    local F;
    for p in pts do (
        F = gS^* p;
        assert(dim F == 1);
        if degree F == 1
        then L = append(L,p)
        else if degree F == 2 and isPresumedRationalNormalCurve F
        then C = append(C,p)
        else D = append(D,p);
    );
    if o.Verbose then (
        << "  -- curves in the pullback via (π_P)|S: lines: " << #L << "; conics: " << #C;
        if #D > 0 then << "; remaining curve degrees: " << toString apply(D, p -> degree(gS^* p));
        << endl;
    );
    linesU := apply(L, p -> mu g^* p);
    if not all(linesU, l -> dim l == 1 and degree l == 1 and isSubset(l,U)) then error "something went wrong: expected to obtain lines on surface U";
    nodesU := apply(C, p -> mu g^* p);
    if not all(nodesU, p -> isPoint p and dim tangentSpace(U,p) > 2) then error "something went wrong: expected to obtain nodes on surface U";
    if #nodesU > 0 and (not U.cache#?"singularLocus") then U.cache#"singularLocus" = (sum nodesU)%U;
    LinesU := (0_U)%U;
    if #linesU > 0 then (
        LinesU = (sum linesU)%U;
        LinesU.cache#"Decomposition" = linesU;
    );
    LinesU
);

isExceptionalLinesFastApplicable = method();
isExceptionalLinesFastApplicable DoublySpecialCubicFourfold := X -> (
    if not isFanoMapStandard X then return false;
    member(recognize X, {"DSCF-V1-1", "DSCF-V1-2", "DSCF-V1-3", "DSCF-V1-7", "DSCF-V1-8", "DSCF-V1-9", "DSCF-V1-11", "DSCF-V1-12", "DSCF-V1-15", "DSCF-V1-16", "DSCF-V1-17", "DSCF-V1-18", "DSCF-V1-21", "DSCF-V1-23", "DSCF-V1-25", "DSCF-V1-26", "DSCF-V1-28", "DSCF-V1-29", "DSCF-V1-30", "DSCF-V1-32", "DSCF-V1-33", "DSCF-V1-35", "DSCF-V1-36", "DSCF-V1-37", "DSCF-V1-38", "DSCF-V1-39"})
);
isExceptionalLinesFastApplicable VerraFourfold := X -> (
    member(recognize X, {"VERRA-V1-1", "VERRA-V1-2", "VERRA-V1-4", "VERRA-V1-5", "VERRA-V1-7", "VERRA-V1-8", "VERRA-V1-9", "VERRA-V1-11", "VERRA-V1-12", "VERRA-V1-14", "VERRA-V1-15", "VERRA-V1-16", "VERRA-V1-18", "VERRA-V1-21", "VERRA-V1-22", "VERRA-V1-23", "VERRA-V1-25", "VERRA-V1-26", "VERRA-V1-28", "VERRA-V1-29", "VERRA-V1-32", "VERRA-V1-33", "VERRA-V1-34", "VERRA-V1-37", "VERRA-V1-39", "VERRA-V1-41", "VERRA-V1-42", "VERRA-V1-43", "VERRA-V1-45", "VERRA-V1-46", "VERRA-V1-47", "VERRA-V1-49", "VERRA-V1-50"})
);

mapFromExceptionalCurves = method(Options => {Verbose => true, Strategy => null, "Normalization" => false, "ForceExperimentalNormalization" => false, "TargetExpDim" => null, "IsK3Type" => true});

mapFromExceptionalCurves EmbeddedProjectiveVariety := o -> U -> (
    if not U.cache#?"exceptionalCurves" then error "exceptional curves not found in cache: method exceptionalCurves() must be called first";
    (L,C) := U.cache#"exceptionalCurves";
    b := null;
    if dim C == -1 then b = 0;
    if dim C == 1 and isPresumedRationalNormalCurve C then b = degree C;
    if b === null then (
        if o.Verbose then << "-- warning: multiple exceptional curves of degree > 1 detected; not yet supported" << endl;
        return;
    );
    mapFromExceptionalCurves(U,(1,1,b),Verbose=>o.Verbose,Strategy=>o.Strategy,"Normalization"=>o#"Normalization","ForceExperimentalNormalization"=>o#"ForceExperimentalNormalization","TargetExpDim"=>o#"TargetExpDim","IsK3Type"=>o#"IsK3Type")
);

mapFromExceptionalCurves (EmbeddedProjectiveVariety,Sequence) := o -> (U,dab) -> (
    if not U.cache#?"exceptionalCurves" then error "exceptional curves not found in cache: method exceptionalCurves() must be called first";
    (L,C) := U.cache#"exceptionalCurves";
    (d,a,b) := dab;
    withNorm := o#"Normalization";
    (eulerExpVal,strSurf) := if o#"IsK3Type" then (2,"K3") else (4,"Horikawa");
    if (not withNorm) and d == 1 and a == 0 and b == 0 then (
        if o.Verbose then << "-- U is already in the target space; defining f as the identity map" << endl;
        return rationalMap super toLegacyRationalMap(1_U);
    );
    toNormU := null;
    if withNorm then (
        if o#"ForceExperimentalNormalization" then (
            try toNormU = inverseNormalizationMapExperimentalRaw(U,"U",eulerExpVal,o.Verbose) else return;
        ) else (
            try toNormU = inverseNormalizationMapRaw(U,"U",eulerExpVal,o.Verbose) else return;
        );
    );
    if withNorm and d == 1 and a == 0 and b == 0 then return toNormU;
    local f;
    expectedTargetSpace := if o#"TargetExpDim" =!= null then " in PP^"|toString(o#"TargetExpDim") else "";
    if toNormU === null then (
        if o.Verbose then << "-- computing the map f from U to the minimal " << strSurf << " surface" << expectedTargetSpace << endl << flush;
        H := random(1,0_U);
        D := {(H,d)};
        if a > 0 and dim L != -1 then D = append(D,(L,a));
        if b > 0 and dim C != -1 then D = append(D,(C,b));
        f = mapDefinedByDivisor(U,D);
    ) else (
        if o.Verbose then << "-- computing the map from the normalization of U to the minimal " << strSurf << " surface" << expectedTargetSpace << endl << flush;
        H' := random(1,0_(target toNormU));
        D' := {(H',d)};
        if a > 0 and dim L != -1 then D' = append(D',(toNormU L,a));
        if b > 0 and dim C != -1 then D' = append(D',(toNormU C,b));
        f = toNormU * mapDefinedByDivisor(image toNormU,D');
    );
    if o#"TargetExpDim" =!= null and o#"TargetExpDim" != dim target f then (
        if o.Verbose then << "-- failed to compute map to minimal " << strSurf << "; result is a map to PP^" << dim target f << " instead of PP^" << o#"TargetExpDim" << endl;
        return null;
    );
    makeImageMapWithStrategy(f,o.Strategy,o#"TargetExpDim",o.Verbose);
    if o.Verbose and o#"IsK3Type" and (not isStandardK3surface image f) then << "-- warning: invariant mismatch for standard K3 surface" << endl;
    f
);

makeImageMapWithStrategy = (f,Str,g,Verb) -> (
    if f#"image" =!= null then return image f;
    if char coefficientRing f <= 65521 then (
        if Verb then << "-- computing the image of f via 'F4' algorithm..." << endl << flush;
        image(f,"F4");
        assert(f#"image" =!= null);
        return;
    );
    if Str =!= "Inverse" and g =!= null then (
        if Verb then << "-- computing the image of f via interpolation..." << endl << flush;
        interpolateImage(f,toList(binomial(g-2,2) : 2),2,Verbose=>Verb);
        assert(f#"image" =!= null);
        return;
    );
    if Verb then << "-- computing the image of f..." << endl << flush;
    image f;
);

linearFormsInConductor = U -> (
    R := ring U;
    K := coefficientRing R;
    z := local z;
    P := K[z_0..z_2];
    phi := map(R,P,random(R^1,R^{3:-1}));
    M := pushFwd(phi,R^1);
    T := Ext^1(M,P^1);
    if T == 0 then return {};
    local E;
    A := apply(gens R,x -> (E = Ext^1(pushFwd(phi,map(R^1,R^1,{{x}})),P^1); flatten entries((matrix E) % presentation target E)));
    flatten entries(vars ring ambient U * sub(mingens kernel sub(last coefficients matrix transpose A,K),ring ambient U))
);

mapFromExceptionalCurvesWithoutNormalization = (U,dab,g,verb) -> (
    (L,C) := U.cache#"exceptionalCurves";
    (d,a,b) := dab;
    if d != 1 or (b > 0 and dim C == 1 and b == degree C and not isPresumedRationalNormalCurve C) then return;
    D := select({(L,a),(C,b)},E -> last E > 0 and dim first E == 1);
    e := sum(D,E -> (last E) * (degree first E));
    if verb then << "-- computing the map f from U to the minimal K3 surface in PP^" << g << " without normalizing U" << endl;
    lin := linearFormsInConductor U;
    if #D == 0 and #lin == 0 then return;
    Y := ⋃(apply(D,E -> (last E) * (first E)) | (if #lin > 0 then {projectiveVariety ideal lin} else {}));
    S := ring ambient U;
    K := coefficientRing S;
    local V; local Z; local q; local r; local A; local F; local f; local T; local W;
    for m from 1 to 4 do (
        V = try random({{m},{m}},Y) else null;
        if V === null then continue;
        Z = if e > 0 and dim(U * V) == 1 and degree(U * V) > e then (U * V) \ Y else null;
        if Z =!= null and not(dim Z == 1 and degree Z == degree(U * V) - e) then continue;
        if Z === null and not (if e == 0 then dim(U * V) <= 0 else dim(U * V) == 1 and degree(U * V) == e) then continue;
        (q,r) = toSequence flatten entries gens ideal V;
        A = lift(if Z === null then basis(m+1,ring U) else super basis(m+1,module sub(ideal Z,ring U)),S);
        F = A * sub((mingens kernel sub(last coefficients((r * A | - q * A) % ideal U),K))^{0..numcols A-1},S);
        if numcols F < g+1 then continue;
        if numcols F > g+1 then (if Z === null then return else continue);
        f = (Hom(U,PP_K^g)) flatten entries F;
        T = ring ambient target f;
        W = projectiveVariety(ideal(symmetricPower(2,vars T) * sub(mingens kernel sub(last coefficients(symmetricPower(2,F) % ideal U),K),T)),MinimalGenerators=>false,Saturate=>false);
        if not isStandardK3surface W then (if Z === null then return else continue);
        forceImage(f,W);
        if verb then << "-- map obtained from sections of degree " << m+1 << " with denominators of degree " << m << (if Z =!= null then " (numerators vanishing on a fixed curve of degree " | (toString degree Z) | ")" else "") << endl;
        return f;
    );
);

contractionWithoutNormalization = (X,U,dab,g,verb) -> (
    if g === null or euler hilbertPolynomial U >= 2 then return;
    if not U.cache#?("MapWithoutNormalization",dab) then U.cache#("MapWithoutNormalization",dab) = try mapFromExceptionalCurvesWithoutNormalization(U,dab,g,verb) else null;
    f := U.cache#("MapWithoutNormalization",dab);
    if f === null then (
        if verb then << "-- the computation without normalizing U did not succeed" << endl;
        return;
    );
    X.cache#"CustomData2" = "Map from U to the K3 surface computed without normalizing U";
    saveAndReturnMap(f,U)
);

saveAndReturnMap = (f,U) -> (
    if f =!= null then U.cache#"MapToMinimalK3Surface" = f;
    return f;
);

cachedMapToMinimalK3Surface = U -> (
    if U.cache#?"MapToMinimalK3Surface" then return U.cache#"MapToMinimalK3Surface";
    if not U.cache#?"MapFromNormalizationToMinimalK3Surface" then return;
    g := U.cache#"MapFromNormalizationToMinimalK3Surface";
    f := (super virtualInverse rationalMap normalization(U,Verbose=>false)) * g;
    forceImage(f,image g);
    U.cache#"MapToMinimalK3Surface" = f
);

contractionMap = method(Options => {Verbose => true, Strategy => null, "ForceNormalization" => false});

contractionMap (EmbeddedProjectiveVariety,HodgeSpecialFourfold) := o -> (U,X) -> (
    if cachedMapToMinimalK3Surface U =!= null then return U.cache#"MapToMinimalK3Surface";
    withNorm := o#"ForceNormalization";
    if not U.cache#?"exceptionalCurves" then error "exceptional curves not found in cache: method exceptionalCurves() must be called first";
    (L,C) := U.cache#"exceptionalCurves";
    f := null;
    genK3 := null;
    if instance(X,DoublySpecialCubicFourfold) then (
        genK3 = last unverifiedExpectedGenusOfK3FromExceptionalCurves(X,U,L,C);
        if genK3 === null or genK3 === 2 then (
            if o.Verbose then (
                << "-- failed to determine expected invariants of the K3 surface Ũ" << endl;
                << "-- skipping computation of the map f : U -> Ũ" << endl;
            );
            return;
        );
    ) else if instance(X,CubicFourfold) or instance(X,GushelMukaiFourfold) then (
        genK3 = lift((discriminant(X)+2)/2,ZZ);
    ) else if instance(X,VerraFourfold) then (
        genK3 = expectedGenusOfK3FromExceptionalCurves(U,L,C);
    );
    -------------------------------------
    --- CubicFourfold and GMFourfold ----
    if recognize X === "GM-V1-24" then (
        if o.Verbose then << "-- computing desingularization of U" << endl;
        f0 := rationalMap((support singularLocus U)_U,2,Dominant=>true);
        if o.Verbose then << "-- computing the map f from U to the minimal K3 surface of degree " << discriminant X << endl;
        H := random(1,0_U);
        f1 := mapDefinedByDivisor(target f0,{(f0 (H*U),1),(f0 (3*C),1),(f0 L,1)});
        f = f0 * f1;
        if dim target f != genK3 then (
            if o.Verbose then << "-- failed to compute map to minimal K3 surface; result is a map to PP^" << dim target f << " instead of PP^" << genK3 << endl;
            return null;
        );
        makeImageMapWithStrategy(f,o.Strategy,genK3,o.Verbose);
        if o.Verbose and (not isStandardK3surface image f) then << "-- warning: invariant mismatch for standard K3 surface" << endl;
        return saveAndReturnMap(f,U);
    );
    if recognize X === "tau-quadric" then (
        f = mapFromExceptionalCurves(U,Verbose=>o.Verbose,"Normalization"=>false);
        f = rationalMap(f,Dominant=>true);
        if o.Verbose then << "-- computing normalization of the surface image" << endl;
        f = rationalMap super toLegacyRationalMap(f * inverse3 normalization(target f,Verbose=>false));
        assert(dim target f == genK3 and f#"image" =!= null);
        if o.Verbose and (not isStandardK3surface image f) then << "-- warning: invariant mismatch for standard K3 surface" << endl;
        return saveAndReturnMap(f,U);
    );
    if recognize X === "C42" then (
        f = mapFromExceptionalCurves(U,(1,1,2),Verbose=>o.Verbose,"Normalization"=>false,"TargetExpDim"=>genK3);
        return saveAndReturnMap(f,U);
    );
    if recognize X === "mukai26''" then (
        f = mapFromExceptionalCurves(U,(1,1,3),Verbose=>o.Verbose,"Normalization"=>false,"TargetExpDim"=>genK3);
        return saveAndReturnMap(f,U);
    );
    if recognize X === "K3 surface of genus 8 with class (9,5)" then (
        f = contractionWithoutNormalization(X,U,(1,0,0),genK3,o.Verbose);
        if f =!= null then return f;
        if withNorm then (
            f = mapFromExceptionalCurves(U,(1,0,0),Verbose=>o.Verbose,"Normalization"=>true,"TargetExpDim"=>genK3);
            return saveAndReturnMap(f,U);
        ) else (
            if o.Verbose then << "-- skipping computation of the map f from U to the minimal K3 surface of degree " << discriminant X << endl << "-- re-run associatedK3surface to finalize computation" << endl;
            return;
        );
    );
    if member(recognize X,{"oneNodalSepticDelPezzoSurfaceC26", "GM-V1-26"}) then (
        f = contractionWithoutNormalization(X,U,(1,1,if dim C == 1 then degree C else 0),genK3,o.Verbose);
        if f =!= null then return f;
        if withNorm then (
            f = mapFromExceptionalCurves(U,Verbose=>o.Verbose,"Normalization"=>true,"ForceExperimentalNormalization"=>false,"TargetExpDim"=>genK3);
            return saveAndReturnMap(f,U);
        ) else (
            if o.Verbose then << "-- skipping computation of the map f from U to the minimal K3 surface of degree " << discriminant X << endl << "-- re-run associatedK3surface to finalize computation" << endl;
            return;
        );
    );
    if recognize X === "FarkasVerra" then (
        if withNorm then (
            f = mapFromExceptionalCurves(U,Verbose=>o.Verbose,"Normalization"=>false);
            f = rationalMap(f,Dominant=>true);
            n := inverseNormalizationMapRaw(image f,"f(U)",2,o.Verbose);
            f = super(f * n);
            assert(f#"image" =!= null);
            if dim target f != genK3 then (
                if o.Verbose then << "-- failed to compute map to minimal K3 surface; result is a map to PP^" << dim target f << " instead of PP^" << genK3 << endl;
                return null;
            );
            if o.Verbose and (not isStandardK3surface image f) then << "-- warning: invariant mismatch for standard K3 surface" << endl;
            return saveAndReturnMap(f,U);
        ) else (
            if o.Verbose then << "-- skipping computation of the map f from U to the minimal K3 surface of degree " << discriminant X << endl << "-- re-run associatedK3surface to finalize computation" << endl;
            return;
        );
    );
    -------------------------------------
    -- IntersectionOfThreeQuadricsInP7 --
    if member(recognize X, {"planeInPP7", "internal-projection-K3-genus-8", "surf-5-6-2-nodal"}) then (
        f = mapFromExceptionalCurves(U,(1,0,0),Verbose=>o.Verbose,"Normalization"=>false,"IsK3Type"=>false);
        return saveAndReturnMap(f,U);
    );
    if recognize X === "surf-5-7-0-1" then (
        f = mapFromExceptionalCurves(U,(1,1,0),Verbose=>o.Verbose,"Normalization"=>false,"IsK3Type"=>false);
        return saveAndReturnMap(f,U);
    );
    if member(recognize X, {"surf-4-3-1-external", "surf-7-1-9"}) then (
        if withNorm then (
            f = mapFromExceptionalCurves(U,(1,0,0),Verbose=>o.Verbose,"Normalization"=>true,"IsK3Type"=>false);
            return saveAndReturnMap(f,U);
        ) else (
            if o.Verbose then << "-- skipping computation of the map f from U to the minimal Horikawa surface" << endl << "-- re-run associatedHorikawaSurface to finalize computation" << endl;
            return;
        );
    );
    if recognize X === "surf-5-10-1" then (
        if withNorm then (
            n1 := rationalMap normalization(U,Verbose=>o.Verbose);
            if o.Verbose then << "-- computing the map f from U to the minimal Horikawa surface" << endl;
            h1 := rationalMap(source n1,tally {n1^* (random(1,0_U)),n1^* L},Dominant=>3);
            f = rationalMap inverse legacyRationalMap(ring target h1,ring target n1,take(gens ring target h1,5));
            if not((f * (inverse f) == 1 and (inverse f) * f == 1)) then error "something went wrong";
            return saveAndReturnMap(f,U);
        ) else (
            if o.Verbose then << "-- skipping computation of the map f from U to the minimal Horikawa surface" << endl << "-- re-run associatedHorikawaSurface to finalize computation" << endl;
            return;
        );
    );
    -------------------------------------
    ---------- DSCF and Verra -----------
    if instance(X,DoublySpecialCubicFourfold) and isStandardK3surface U then (
        f = mapFromExceptionalCurves(U,(1,0,0),Verbose=>o.Verbose,"Normalization"=>false);
        return saveAndReturnMap(f,U);
    );
    if (instance(X,DoublySpecialCubicFourfold) and isFanoMapStandard X and recognize X === "DSCF-V1-20") or (instance(X,VerraFourfold) and member(recognize X,{"VERRA-V1-31","VERRA-V1-40","VERRA-V1-48"})) then (
        f = contractionWithoutNormalization(X,U,(1,1,2),genK3,o.Verbose);
        if f =!= null then return f;
        if withNorm then (
            f = mapFromExceptionalCurves(U,(1,1,2),Verbose=>o.Verbose,"Normalization"=>true,"TargetExpDim"=>genK3);
            return saveAndReturnMap(f,U);
        ) else (
            if o.Verbose then << "-- skipping computation of the map f from U to the minimal K3 surface of genus " << genK3 << endl << "-- re-run polarizedK3surface to finalize computation" << endl;
            return;
        );
    );
    -------------------------------------
    (EulerExpVal,IsK3Type) := if instance(X,IntersectionOfThreeQuadricsInP7) then (4,false) else (2,true);
    if IsK3Type then (
        f = contractionWithoutNormalization(X,U,(1,1,if dim C == 1 then degree C else 0),genK3,o.Verbose);
        if f =!= null then return f;
    );
    if withNorm or euler hilbertPolynomial U == EulerExpVal then (
        f = mapFromExceptionalCurves(U,Verbose=>o.Verbose,Strategy=>o.Strategy,"Normalization"=>(euler hilbertPolynomial U != EulerExpVal),"TargetExpDim"=>genK3,"IsK3Type"=>IsK3Type);
    );
    if f === null and o.Verbose then (
        << "-- skipping computation of the map f : U -> Ũ" << endl;
        << "-- re-run the function to try finalizing computation" << endl;
    );
    saveAndReturnMap(f,U)
);
