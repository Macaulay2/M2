
------------------------------------------------------------------------
---------------- Mirror fourfolds: computing surfaces U ----------------
------------------------------------------------------------------------

surfaceDeterminingInverseOfFanoMap = method(Options => {Verbose => false, Strategy => null});

surfaceDeterminingInverseOfFanoMap HodgeSpecialFourfold := o -> X -> (
    if (surface X).cache#?("surfaceDeterminingInverseOfFanoMap",ideal X) then return (surface X).cache#("surfaceDeterminingInverseOfFanoMap",ideal X);
    a := degreeHypersurface X;
    Str := o.Strategy;
    if Str === null then (
        Str = "Interpolate";
        if member(recognize X,{"planeInPP7", "quinticDelPezzoSurface", "quarticScrollSurface", "tau-quadric", "GM-V1-4"}) then Str = "Inverse";
        if member(recognize X,{"C38Coble", "FarkasVerra", "K3 surface of genus 8 with class (9,5)", "GM-V1-24", "GM-V1-31", "GM-V1-26", "GM-V1-34"}) and char coefficientRing X <= 65521 then Str = "F4";
    );
    mu := fanoMap X;
    if Str === "Inverse" then (
        if o.Verbose then << "-- computing inverse of the restriction of the Fano map..." << endl << flush;
        muInv := inverse3(mu|X);
        if o.Verbose then << "-- inverse map computed: defined by forms of degree " << degreeOfDefiningForms muInv << endl << flush;
        if not X.cache#?"rationalParametrization" then X.cache#"rationalParametrization" = muInv;
        Ui := projectiveVariety(if member(recognize X,{"planeInPP7", "tau-quadric", "GM-V1-4"}) then gens saturate ideal matrix muInv else matrix muInv);
        if not isSurfaceUknownToNotNeedRefining X then Ui = refineSurfaceU(Ui, o.Verbose);
        Ui.cache#"strategy for surface U" = Str;
        if o.Verbose then << "-- result: " << ? Ui << endl << flush;
        return (surface X).cache#("surfaceDeterminingInverseOfFanoMap",ideal X) = Ui;
    );
    mu = super mu;
    if Str === "Interpolate" then (W := Var image mu; iW := lift(3 - (2*(sectionalGenus W)-2)/(degree W),ZZ));
    m := numgens ambient target map X -1;
    if o.Verbose then << "-- needed " << m << " steps" << endl << flush;
    local mu';
    U := Var trim sum apply(m,j ->
        (
            if o.Verbose then <<"-- (step "<<j+1<<" of "<<m<<")"<<endl;
            mu' = mu|(X * random(a,surface X));
            if Str === "DirectImage"
            then ideal image mu'
            else if Str === "F4"
            then ideal image(mu',"F4")
            else if Str === "Interpolate"
            then ideal interpolateImage(mu',append(flatten degrees ideal W,iW),iW,Verbose=>o.Verbose)
            else error "unrecognized Strategy; available strategies are: \"DirectImage\", \"F4\", \"Interpolate\""
        )
    );
    if recognize X === "NotRecognized" then U = interpolateTop(U,Verbose=>verbosityInterpolateTop(o.Verbose),cache=>true);
    if member(recognize X,{"FarkasVerra", "tau-quadric", "surf-5-6-2-nodal"}) then U = top U;
    if recognize X === "surf-7-1-9" then (if o.Verbose then <<"-- removing cubic scroll component from surface"<<endl; U = U \ Fano Fano(1,U));
    if not isSurfaceUknownToNotNeedRefining X then U = refineSurfaceU(U, o.Verbose);
    U.cache#"strategy for surface U" = Str;
    if o.Verbose then << "-- result: " << ? U << endl << flush;
    (surface X).cache#("surfaceDeterminingInverseOfFanoMap",ideal X) = U
);

surfaceDeterminingInverseOfFanoMap DoublySpecialCubicFourfold := o -> X -> (
    mu := fanoRationalMap(X,Verbose=>o.Verbose);
    if mu.cache#?("surfaceDeterminingInverseOfFanoMap",X) then return mu.cache#("surfaceDeterminingInverseOfFanoMap",X);
    if o.Verbose then << "-- restricting Fano map to the cubic fourfold" << endl;
    U := surfaceFromBaseLocusOfInverseFanoMap(X,mu,o.Strategy,o.Verbose);
    mu.cache#("surfaceDeterminingInverseOfFanoMap",X) = U
);

surfaceDeterminingInverseOfFanoMap VerraFourfold := o -> X -> (
    if (surface X).cache#?("surfaceDeterminingInverseOfFanoMap",ideal X) then return (surface X).cache#("surfaceDeterminingInverseOfFanoMap",ideal X);
    mu := fanoRationalMap(X,Verbose=>o.Verbose);
    if o.Verbose then << "-- restricting Fano map to the Verra fourfold" << endl;
    U := surfaceFromBaseLocusOfInverseFanoMap(X,mu,o.Strategy,o.Verbose);
    (surface X).cache#("surfaceDeterminingInverseOfFanoMap",ideal X) = U
);

surfaceFromBaseLocusOfInverseFanoMap = (X,mu,Str,Verb) -> ( -- used for DSCF and Verra fourfolds
    Str = setStrategyForUnderlyingK3(X,Str);
    mu' := mu|X;
    local eta;
    if Str === "Inverse" then (
        if Verb then << "-- computing inverse of the restricted map..." << endl << flush;
        eta = inverse3 mu';
        if Verb then << "-- inverse map computed: defined by forms of degree " << degreeOfDefiningForms eta << endl << flush;
    ) else if Str === "Approximate" then (
        if Verb then << "-- computing approximate inverse of the restricted map..." << endl << flush;
        eta = rationalMap approximateInverseMap(toLegacyRationalMap mu',Verbose=>Verb,Certify=>false);
        if Verb then << "-- approximate inverse computed: defined by forms of degree " << degreeOfDefiningForms eta << endl << flush;
    ) else (
        error("invalid strategy: '" | (toString Str) | "'; available options are \"Inverse\" or \"Approximate\"");
    );
    if Verb then << "-- analyzing the base locus of the inverse map..." << endl;
    B := projectiveVariety(trim lift(ideal matrix eta,ring ambient source eta),Saturate=>true); -- fast base-locus computation
    if dim B < 2 then error "base locus dimension of at least 2 required";
    U := B;
    if dim B > 2 then (
        topB := interpolateTop(B,Verbose=>verbosityInterpolateTop(Verb),cache=>true);
        U = B \ topB;
        if dim U != 2 then error "extraction failed: dimension of (B \\ top(B)) is not 2";
    );
    if not isSurfaceUknownToBeAlreadyEquidimensional(X,mu) then (
        if Verb then << "-- surface found in base locus; verifying equidimensionality..." << endl;
        tU := interpolateTop(U,Verbose=>verbosityInterpolateTop(Verb),cache=>true);
        if dim tU != 2 then error "internal error encountered: unexpected dimension after interpolating the top-dimensional part of surface U";
        if tU != U then (
            U = tU;
            if Verb then << "-- removed components of dimension < 2" << endl;
            mu.cache#"surface U is already equidimensional" = false;
        ) else (
            if Verb then << "-- equidimensionality verified" << endl;
            mu.cache#"surface U is already equidimensional" = true;
        );
    ) else (
        if Verb then << "-- surface found in base locus; equidimensionality already known, skipping..." << endl;
    );
    if not isSurfaceUknownToNotNeedRefining X then U = refineSurfaceU(U,Verb);
    if not U.cache#?"top" then U.cache#"top" = U;
    if Str === "Inverse" then U.cache#"birational maps from X to W and from W to X" = (mu',eta);
    U.cache#"strategy for surface U" = Str;
    if Verb then << "-- result: " << ? U << endl << flush;
    U
);

refineSurfaceU = (U,verb) -> (
    if verb then << "-- projecting to PP^3 for surface decomposition" << endl;
    pr := legacyRationalMap for i to 3 list random(1, ring ambient U);
    Z := projectiveVariety kernel(map toLegacyRationalMap(pr|U), SubringLimit=>1);
    if not (dim Z == 2 and codim Z == 1) then error "internal error encountered: expected the projection of the surface U to be a surface in PP^3";
    degreeChanged := degree U != degree Z;
    if verb and degreeChanged then << "  -- surface degree (before, after): " << (degree U, degree Z) << endl;
    decZ := decompose Z;
    if #decZ == 1 then (
        if verb then << "  -- surface was already irreducible" << endl;
        return U;
    );
    d := if degreeChanged then ceiling(sum(decZ,degree)/2)-1 else ceiling((degree U)/2)-1;
    Z1 := select(decZ, D -> dim D == 2 and degree D <= d);
    if #Z1 == 0 then error("unsupported surface decomposition; component degrees: "|(toString apply(decZ, degree)));
    if verb then << "  -- removing " << #Z1 << " components of degrees " << apply(Z1, degree) << endl;
    A := apply(Z1, D -> pr^* D);
    if apply(A,degree) != apply(Z1,degree) then error "internal error encountered: unexpected degrees of the components to be removed from the surface U";
    vU := U;
    for D in A do vU = vU \\ D;
    if dim vU != 2 then error("unsupported surface decomposition; component degrees: "|(toString apply(decZ, degree)));
    B := select(A, D -> degree D <= 3);
    if #B == 0 or degreeChanged then return vU;
    if verb then << "  -- tracking curves on the surface" << (if #A != #B then " (some curves ignored)..." else "...") << endl << flush;
    W := apply(B, D -> support interpolateTop(U * D, Verbose=>verbosityInterpolateTop(verb), cache=>true));
    W = apply(select(apply(W, D -> vU * D), E -> dim E == 1), F -> support interpolateTop(F, Verbose=>verbosityInterpolateTop(verb), cache=>true));
    W = apply(sort apply(W, C -> (degree C, C)), last);
    if not all(W, C -> dim C == 1 and isSubset(C,vU)) then error "internal error encountered: expected curves on the surface U";
    if #W > 0 then (
        vU.cache#"special curves on U" = W;
        if verb then << "  -- collected curves of degrees: " << apply(W, degree) << endl;
    );
    vU
);

isSurfaceUknownToNotNeedRefining = method();
isSurfaceUknownToNotNeedRefining DoublySpecialCubicFourfold := X -> isFanoMapStandard(X) and member(recognize X, {"DSCF-V1-1", "DSCF-V1-2", "DSCF-V1-3", "DSCF-V1-7", "DSCF-V1-9", "DSCF-V1-12", "DSCF-V1-16", "DSCF-V1-17", "DSCF-V1-18", "DSCF-V1-21", "DSCF-V1-25", "DSCF-V1-26", "DSCF-V1-28", "DSCF-V1-29", "DSCF-V1-30", "DSCF-V1-32", "DSCF-V1-33", "DSCF-V1-35", "DSCF-V1-36", "DSCF-V1-37", "DSCF-V1-38", "DSCF-V1-39", "DSCF-V1-40"});
isSurfaceUknownToNotNeedRefining IntersectionOfThreeQuadricsInP7 := X -> not member(recognize X, {"surf-7-1-9", "NotRecognized"});
isSurfaceUknownToNotNeedRefining GushelMukaiFourfold := isSurfaceUknownToNotNeedRefining CubicFourfold := X -> true;
isSurfaceUknownToNotNeedRefining HodgeSpecialFourfold := X -> false;

isSurfaceUknownToBeAlreadyEquidimensional = (X,mu) -> (
    if mu.cache#?"surface U is already equidimensional" then return mu.cache#"surface U is already equidimensional";
    if isFanoMapStandard(X) and member(recognize X,{"DSCF-V1-13", "DSCF-V1-15", "DSCF-V1-18", "DSCF-V1-20", "DSCF-V1-25", "DSCF-V1-27", "DSCF-V1-36"}) then (
        return mu.cache#"surface U is already equidimensional" = false;
    );
    if isFanoMapStandard(X) and member(recognize X, {"DSCF-V1-1", "DSCF-V1-2", "DSCF-V1-3", "DSCF-V1-4", "DSCF-V1-5", "DSCF-V1-6", "DSCF-V1-7", "DSCF-V1-8", "DSCF-V1-9", "DSCF-V1-10", "DSCF-V1-11", "DSCF-V1-12", "DSCF-V1-14", "DSCF-V1-16", "DSCF-V1-17", "DSCF-V1-19", "DSCF-V1-21", "DSCF-V1-22", "DSCF-V1-23", "DSCF-V1-24", "DSCF-V1-26", "DSCF-V1-28", "DSCF-V1-29", "DSCF-V1-30", "DSCF-V1-31", "DSCF-V1-32", "DSCF-V1-33", "DSCF-V1-34", "DSCF-V1-35", "DSCF-V1-37", "DSCF-V1-38", "DSCF-V1-39", "DSCF-V1-40"}) then (
        return mu.cache#"surface U is already equidimensional" = true;
    );
    false
);

setStrategyForUnderlyingK3 = (X,Str) -> (
    if Str =!= null then return Str;
    if isFanoMapStandard X then (
        if member(recognize X,{"DSCF-V1-13","DSCF-V1-18","DSCF-V1-24","DSCF-V1-25","DSCF-V1-27","DSCF-V1-31","DSCF-V1-40","VERRA-V1-42","VERRA-V1-50"}) then return "Approximate";
        return "Inverse";
    );
    if isFanoMapToP2xP2 X then (
        if member(recognize X,{"DSCF-V1-2", "DSCF-V1-3", "DSCF-V1-6", "DSCF-V1-8", "DSCF-V1-9", "DSCF-V1-12", "DSCF-V1-21", "DSCF-V1-26", "DSCF-V1-30", "DSCF-V1-33", "DSCF-V1-36", "DSCF-V1-39"}) then return "Inverse";
        return "Approximate";
    );
    "Inverse"
);

getInverseFanoMap = method();
getInverseFanoMap SurfaceAssociatedToRationalFourfold := Utilde -> (
    (mu,U,C,f) := building Utilde;
    if not U.cache#?"birational maps from X to W and from W to X" then error "birational maps between fourfolds X and W not found in cache; the K3 surface may have been computed using an unsuitable strategy";
    last U.cache#"birational maps from X to W and from W to X"
);
getInverseFanoMap DoublySpecialCubicFourfold := X -> (
    (S,P) := surfaces X;
    if not S.cache#?("FanoMapDSCF",P) then error "Fano map not found in cache; polarizedK3surface or mirrorFourfold must be called first";
    mu := fanoRationalMap X;
    if not mu.cache#?("surfaceDeterminingInverseOfFanoMap",X) then error "inverse of Fano map not found in cache; polarizedK3surface or mirrorFourfold must be called first";
    U := surfaceDeterminingInverseOfFanoMap(X,Verbose=>false);
    if not U.cache#?"birational maps from X to W and from W to X" then error "birational maps between fourfolds X and W not found in cache; polarizedK3surface may have been computed using an unsuitable strategy";
    last U.cache#"birational maps from X to W and from W to X"
);
getInverseFanoMap VerraFourfold := X -> (
    S := surface X;
    if not S.cache#?("surfaceDeterminingInverseOfFanoMap",ideal X) then error "surface determining the inverse of the Fano map not found in cache; polarizedK3surface or mirrorFourfold must be called first";
    U := surfaceDeterminingInverseOfFanoMap(X,Verbose=>false);
    if not U.cache#?"birational maps from X to W and from W to X" then error "birational maps between fourfolds X and W not found in cache; polarizedK3surface may have been computed using an unsuitable strategy";
    last U.cache#"birational maps from X to W and from W to X"
);

mirrorFourfold = method(TypicalValue => HodgeSpecialFourfold, Options => {Verbose => false, Strategy => null, Singular => null});

mirrorFourfold CubicFourfold := mirrorFourfold GushelMukaiFourfold := mirrorFourfold IntersectionOfThreeQuadricsInP7 := mirrorFourfold VerraFourfold := o -> X -> (
    if X.cache#?(surface X,"associatedFourfold") then return X.cache#(surface X,"associatedFourfold");
    if o.Verbose then <<"-- computing the Fano map"<<endl;
    mu := fanoMap(X,Singular=>o.Singular,Verbose=>o.Verbose);
    if o.Verbose then <<"-- computing the surface U corresponding to the given fourfold"<<endl;
    U := surfaceDeterminingInverseOfFanoMap(X,Verbose=>o.Verbose,Strategy=>o.Strategy);
    W := specialFourfold(U,Var target mu,InputCheck=>0);
    W.cache#(surface W,"associatedFourfold") = X;
    X.cache#(surface X,"associatedFourfold") = W
);

mirrorFourfold DoublySpecialCubicFourfold := o -> X -> (
    mu := fanoRationalMap(X,Verbose=>o.Verbose);
    if mu.cache#?("mirrorFourfold",X) then return mu.cache#("mirrorFourfold",X);
    U := surfaceDeterminingInverseOfFanoMap(X,Verbose=>o.Verbose,Strategy=>o.Strategy);
    W := specialFourfold(U,target mu,InputCheck=>0);
    W.cache#(U,"associatedFourfold") = X;
    mu.cache#("mirrorFourfold",X) = W
);

mirrorFourfold HodgeSpecialFourfold := o -> X -> (
    if not X.cache#?(surface X,"associatedFourfold") then error "can't find associated fourfold";
    X.cache#(surface X,"associatedFourfold")
);
