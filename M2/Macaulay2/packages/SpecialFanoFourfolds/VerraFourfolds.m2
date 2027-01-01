
------------------------------------------------------------------------
--------------------------- Verra fourfolds ----------------------------
------------------------------------------------------------------------

VerraFourfold = new Type of HodgeSpecialFourfold;

globalAssignment VerraFourfold;

VerraFourfold.synonym = "Verra fourfold";

verraFourfold = method(TypicalValue => VerraFourfold, Options => {InputCheck => 1, Verbose => false});

verraFourfold (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := o -> (S,X,V) -> (
    if not (ring ideal S === ring ideal X and ring ideal X === ring ideal V) then error "expected varieties in the same ambient space";
    if dim S != 2 then error "expected a surface";
    if not (dim ambient V == 9 and dim V == 5 and degree V == 6 and degrees V == {({2},9)} and dim X == 4 and degrees X == {({2},10)} and isSubset(X,V)) then error "expected a quadric section of a cone over PP^2 x PP^2 in PP^9";
    i := o.InputCheck;
    if not(instance(i,ZZ) and i >= -1) then error inputCheckMessage;
    if i >= 0 then (
        if not isSubset(S,X) then error "the given surface is not contained in the fourfold";
        if isSubset(vertexOfConeOverP2xP2 V,X) then error "the fourfold passes through the vertex of the cone";
    );
    Fourfold := new VerraFourfold from X;
    if Fourfold#?"SurfaceContainedInTheFourfold" then Fourfold#"SurfaceContainedInTheFourfold" = prepend(S,Fourfold#"SurfaceContainedInTheFourfold") else Fourfold#"SurfaceContainedInTheFourfold" = {S};
    X.cache#"AmbientFivefold" = V;
    if i >= 1 and char coefficientRing X != 2 then (
        -- X is smooth if and only if it does not pass through the vertex of V and its branch divisor is smooth
        B := branchDivisor Fourfold;
        if not (dim B == 3 and dim singularLocus B == -1) then error "expected a smooth fourfold";
    );
    if i >= 2 then (
        if not isSmooth S then error "expected a smooth surface";
        if o.Verbose then <<"-- smoothness of the surface verified (assuming equidimensionality)"<<endl;
    );
    if i >= 3 then if not isSmooth X then error "expected a smooth fourfold"; -- redundant in characteristic different from 2
    if i >= 4 then (
        if S != top S then error "expected an irreducible reduced surface";
        if o.Verbose then <<"-- equidimensionality of the surface verified"<<endl;
    );
    Fourfold
);

verraFourfold (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := o -> (S,X) -> (
    if not (dim ambient X == 9 and dim X == 4 and degrees X == {({2},10)}) then error "expected a quadric section of a cone over PP^2 x PP^2 in PP^9";
    V := if X.cache#?"AmbientFivefold" then X.cache#"AmbientFivefold" else varietyDefinedBylinearSyzygies X;
    verraFourfold(S,X,V,InputCheck=>o.InputCheck,Verbose=>o.Verbose)
);

verraFourfold MultiprojectiveVariety := o -> S -> (
    if not(instance(o.InputCheck,ZZ) and o.InputCheck >= -1) then error inputCheckMessage;
    if dim S != 2 then error "expected a surface";
    if shape S === {2,2} then return verraFourfold(liftOfSurfaceInP2xP2(S,Verify=>(o.InputCheck >= 1)),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    Y := ambientVariety S;
    if shape S === {9} and dim Y == 4 then return verraFourfold(S,Y,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if shape S === {9} and dim Y == 5 then return verraFourfold(S,Y * random(2,S),Y,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    error "expected a surface in PP^2 x PP^2, or a surface in PP^9 which is a subvariety of a cone over PP^2 x PP^2 or of a Verra fourfold";
);

------------------------------------------------------------------------
------------------ The cone over PP^2 x PP^2 in PP^9 -------------------
------------------------------------------------------------------------

coneDiagramOverP2xP2 = P -> (
    if not(shape P === {2,2} and codim P == 0) then error "internal error encountered: expected PP^2 x PP^2";
    s := segreEmbedding P;
    s = rationalMap(s,image s);
    f := cone target s;
    V := source f;
    if not V.cache#?"mapFromConeOverP2xP2" then (
        (u,v) := toSequence P#"multigens";
        F := flatten entries s;
        t := gens ring ambient target s;
        M := (map(ring ambient V,ring ambient target s,take(gens ring ambient V,9))) matrix table(3,3,(a,b) -> t_(position(F,g -> g == u_a * v_b)));
        if ideal minors(2,M) != ideal V then error "internal error encountered: unable to find the matrix defining the cone";
        V.cache#"matrixOfConeOverP2xP2" = M;
        V.cache#"mapFromConeOverP2xP2" = f * inverse s;
    );
    (V,f,s)
);

mapFromConeOverP2xP2 = V -> (
    if V.cache#?"mapFromConeOverP2xP2" then return V.cache#"mapFromConeOverP2xP2";
    C := first coneDiagramOverP2xP2 PP_(coefficientRing V)^{2,2};
    if V.cache#?"mapFromConeOverP2xP2" then return V.cache#"mapFromConeOverP2xP2";
    f := V ===> C;
    V.cache#"matrixOfConeOverP2xP2" = (map(ring ambient V,ring ambient C,matrix f)) C.cache#"matrixOfConeOverP2xP2";
    V.cache#"mapFromConeOverP2xP2" = (f||C) * mapFromConeOverP2xP2 C
);

matrixOfConeOverP2xP2 = V -> (
    if not V.cache#?"matrixOfConeOverP2xP2" then mapFromConeOverP2xP2 V;
    V.cache#"matrixOfConeOverP2xP2"
);

vertexOfConeOverP2xP2 = (cacheValue "VertexOfCone") (V -> projectiveVariety ideal jacobian ideal V);

-- (q,p,q(p),d_p q), where X = V * {q = 0} and p is the vertex of V: q(x + t*p) = q(x) + t*(d_p q)(x) + t^2*q(p)
quadricSectionOfConeOverP2xP2 = X -> (
    V := ambientFivefold X;
    R := ring ambient V;
    c := toList coordinates vertexOfConeOverP2xP2 V;
    q := first select(flatten entries gens ideal X,g -> g % ideal V != 0);
    (q,c,(map(coefficientRing V,R,c)) q,sum(#c,j -> c_j * diff(R_j,q)))
);

liftOfSurfaceInP2xP2 = method(Options => {Verify => true, RaiseError => true});
liftOfSurfaceInP2xP2 MultiprojectiveVariety := o -> S -> (
    if S.cache#?"rationalParametrization" then (
        phi := parametrize S;
        if codim source phi == 0 and shape source phi === {2} then (
            if S.cache#?"PlaneRepresentation" then phi.cache#"PlaneRepresentation" = S.cache#"PlaneRepresentation";
            return liftOfSurfaceInP2xP2(phi,Verify=>o.Verify,RaiseError=>o.RaiseError);
        );
    );
    returnOrRaiseError := errMsg -> if o.RaiseError then error errMsg else errMsg;
    if o.Verify and #basisMem({2,2},S) == 0 then return returnOrRaiseError "the surface is not contained in any hypersurface of bidegree (2,2); consequently, its lift to a hyperplane section of the cone over PP^2 x PP^2 is not contained in any Verra fourfold";
    V := first coneDiagramOverP2xP2 ambient S;
    T := ((mapFromConeOverP2xP2 V)^* S) * random(1,0_V);
    if S.cache#?"PlaneRepresentation" then T.cache#"PlaneRepresentation" = S.cache#"PlaneRepresentation";
    T % V
);
liftOfSurfaceInP2xP2 RationalMap := o -> phi -> (
    (V,f,s) := coneDiagramOverP2xP2 ambient target phi;
    sigma := phi * s;
    pol := (ideal random(degreeOfDefiningForms sigma,baseLocus sigma))_0;
    psi := (Hom(source phi,ambient V)) append(flatten entries sigma,pol);
    returnOrRaiseError := errMsg -> if o.RaiseError then error errMsg else errMsg;
    if o.Verify then (
        Q := image(psi,2);
        if #basisMem({2},Q) <= 9 or isSubset(vertexOfConeOverP2xP2 V,Q) then return returnOrRaiseError "a general lift of the surface to the cone over PP^2 x PP^2 is not contained in any quadric section that avoids the vertex; consequently, this lift is not contained in any Verra fourfold";
    );
    T := image psi;
    if dim T != 2 then return returnOrRaiseError "the image of the map is not a surface";
    T.cache#"rationalParametrization" = rationalMap(psi,T);
    if phi.cache#?"PlaneRepresentation" then T.cache#"PlaneRepresentation" = phi.cache#"PlaneRepresentation";
    if o.Verify then (
        phi' := psi * (mapFromConeOverP2xP2 V);
        if super phi != phi' then error "internal error encountered: the projection of the lift does not agree with the given parametrization";
        if phi.cache#?"PlaneRepresentation" then (
            (D,M) := phi.cache#"PlaneRepresentation";
            (a,b,c,g) := take(expectedInvariantsOfPlaneRepresentation(D,M),4);
            if degree T != a + 2*b + c then return returnOrRaiseError("unexpected degree (" | (toString degree T) | " instead of " | (toString(a + 2*b + c)) | "): the linear systems may have base points or fixed components");
            if sectionalGenus T != g then return returnOrRaiseError("unexpected sectional genus (" | (toString sectionalGenus T) | " instead of " | (toString g) | "): the surface may be singular along a curve");
            T' := if phi#"image" =!= null then image phi else image phi';
            if multidegreeOfSurfaceInPnxPm T' != (a,b,c) then return returnOrRaiseError "unexpected multidegree: the map may not be birational onto its image, or the linear systems may have base points or fixed components";
            -- T is the image of the blow-up Bl of PP^2 at r = #M general points via a birational morphism, which can only contract disjoint
            -- (-1)-curves (for r >= 10 this relies on the SHGH conjecture), and the singular locus of T is finite by the check on the sectional
            -- genus: hence T is smooth if and only if chi(O_T) = 1, and in this case T = Bl if and only if e(T) = 3 + r
            if euler hilbertPolynomial T == 1 and eulerCharacteristic T == 3 + #M then T.cache#"FiniteNumberOfNodes" = 0;
        );
    );
    T % V
);

------------------------------------------------------------------------
------------------------- The double cover -----------------------------
------------------------------------------------------------------------

doubleCover = method(Options => {Verify => true});
doubleCover VerraFourfold := o -> X -> (
    S := surface X;
    if X.cache#?(S,"doubleCover") then return X.cache#(S,"doubleCover");
    f := (mapFromConeOverP2xP2 ambientFivefold X)|X;
    if o.Verify and not(isMorphism f and degree f == 2) then error "internal error encountered: expected a double cover of PP^2 x PP^2";
    X.cache#(S,"doubleCover") = f
);

coveringInvolution = method(Options => {Verify => true});
coveringInvolution VerraFourfold := o -> X -> (
    S := surface X;
    if X.cache#?(S,"coveringInvolution") then return X.cache#(S,"coveringInvolution");
    (q,c,qp,dq) := quadricSectionOfConeOverP2xP2 X;
    if qp == 0 then error "the fourfold passes through the vertex of the cone";
    f := (Hom(X,X)) apply(#c,j -> qp * (ring ambient X)_j - c_j * dq);
    if o.Verify then (
        f = check f;
        if not(isMorphism f and f * f == 1) then error "internal error encountered: expected an involution";
        f#"inverse" = f;
    );
    X.cache#(S,"coveringInvolution") = f
);

conjugate VerraFourfold := X -> (
    S := surface X;
    if X.cache#?(S,"conjugate") then return X.cache#(S,"conjugate");
    i := coveringInvolution X;
    T := i S;
    if T == S then return X.cache#(S,"conjugate") = X;
    Y := verraFourfold(T,projectiveVariety ring X,ambientFivefold X,InputCheck=>0);
    Y.cache#(T,"conjugate") = X;
    X.cache#(S,"conjugate") = Y
);

branchDivisor = method();
branchDivisor VerraFourfold := X -> (
    S := surface X;
    if X.cache#?(S,"branchDivisor") then return X.cache#(S,"branchDivisor");
    V := ambientFivefold X;
    P := target mapFromConeOverP2xP2 V;
    (q,c,qp,dq) := quadricSectionOfConeOverP2xP2 X;
    if qp == 0 then error "the fourfold passes through the vertex of the cone";
    R := ring ambient V;
    (u,v) := toSequence P#"multigens";
    j := position(c,t -> t != 0);
    J := sub(jacobian matrix{flatten entries matrixOfConeOverP2xP2 V | {R_j}},coefficientRing V);
    y := matrix{flatten table(3,3,(a,b) -> u_a * v_b) | {0_(ring P)}};
    X.cache#(S,"branchDivisor") = projectiveVariety((map(ring P,R,y * sub(inverse J,ring P))) ideal(dq^2 - 4*qp*q),Saturate=>false)
);

quadricFibrations = method();
quadricFibrations VerraFourfold := X -> (
    S := surface X;
    if X.cache#?(S,"quadricFibrations") then return X.cache#(S,"quadricFibrations");
    F := (ideal branchDivisor X)_0;
    (u,v) := (matrix {take(gens ring F,3)}, matrix {drop(gens ring F,3)});
    (h1,h2) := toSequence apply(projectionMaps doubleCover X,p -> quadricFibration(p,Verify=>true));
    -- F = v^T*A(u)*v = u^T*B(v)*u, where u and v are the coordinates of the two factors: the discriminant loci of h1 and h2 are
    -- defined by det A(u) and det B(v)
    A := (1/2) * diff(transpose v,diff(v,F));
    B := (1/2) * diff(transpose u,diff(u,F));
    h1.cache#"discriminantLocusOfQuadricFibration" = projectiveVariety(ideal sub(det A,matrix{gens ring ambient target h1 | {0,0,0}}),Saturate=>false);
    h2.cache#"discriminantLocusOfQuadricFibration" = projectiveVariety(ideal sub(det B,matrix{{0,0,0} | gens ring ambient target h2}),Saturate=>false);
    X.cache#(S,"quadricFibrations") = (h1,h2)
);

quadricFibration VerraFourfold := o -> X -> (
    S := surface X;
    if X.cache#?(S,"quadricFibrationWithSection") then return X.cache#(S,"quadricFibrationWithSection");
    (h1,h2) := quadricFibrations X;
    f := mapFromConeOverP2xP2 ambientFivefold X;
    if isPoint(S * h1^* point target h1) then (
        X.cache#(S,"divisorForFanoMapVerra") = f^* random({{0,1}},0_(target f));
        return X.cache#(S,"quadricFibrationWithSection") = h1;
    );
    if isPoint(S * h2^* point target h2) then (
        X.cache#(S,"divisorForFanoMapVerra") = f^* random({{1,0}},0_(target f));
        return X.cache#(S,"quadricFibrationWithSection") = h2;
    );
    error "the surface is not a section of any of the two quadric fibrations: not implemented yet";
);

hasRationalSection VerraFourfold := X -> (
    try quadricFibration X;
    X.cache#?(surface X,"quadricFibrationWithSection")
);

------------------------------------------------------------------------
--------------------- Description and discriminant ---------------------
------------------------------------------------------------------------

netTexDescription VerraFourfold := o -> X -> (
    if o#"UseName" and hasAttribute(X,ReverseDictionary) then return (
        toString getAttribute(X,ReverseDictionary),
        texMath getAttribute(X,ReverseDictionary)
    );
    if o#"Short" then (
        if compStatusLatticeDisc X > 0 then return (
            shortDescriptionFourfold(X,false),
            texMath shortDescriptionFourfoldTeX(X,false)
        ) else return (
            "Verra fourfold",
            "\\text{Verra fourfold}"
        );
    );
    S := surface X;
    (netX,texX) := netTexDescription projectiveVariety ring X;
    netS := surfaceDescription(9,S);
    texS := last netTexDescription(S,"Ambient"=>false,"NumericalInvariants"=>true);
    netStr := net("Verra fourfold: " | netX);
    netStr = netStr || net "ambient fivefold: cone over PP^2 x PP^2";
    netStr = netStr || net("surface: " | netS);
    texStr := "\\begin{aligned}&\\text{Verra fourfold: }" | texX;
    texStr = texStr | newline | "\\\\&\\text{ambient fivefold: cone over }\\mathbb{P}^{2}\\times\\mathbb{P}^{2}";
    texStr = texStr | newline | "\\\\&\\text{surface: }" | texS;
    if compStatusLatticeDisc X > 0 then (
        d := discriminant X;
        M := X.cache#(S,"LatticeIntersectionMatrix");
        netStr = netStr || net "lattice discriminant:";
        netStr = netStr || ((net "-det(") | (net M) | net(") = " | (toString d)));
        texStr = texStr | newline | "\\\\&\\text{lattice discriminant:}";
        texStr = texStr | newline | "\\\\&-\\det" | (texMath M) | " = " | (texMath d);
    );
    (netStr,texStr | "\\end{aligned}")
);

describe VerraFourfold := X -> (
    S := surface X;
    d := discriminant X;
    M := X.cache#(S,"LatticeIntersectionMatrix");
    (netS,texS) := netTexDescription(S,"Ambient"=>false,"NumericalInvariants"=>true,"Indent"=>0);
    netDescr := net "Special Verra fourfold";
    netDescr = netDescr || ((net("of discriminant " | (toString d) | " = -det(")) | (net M) | (net ")"));
    netDescr = netDescr || ("containing a " | netS);
    texDescr := "\\begin{aligned}&\\text{Special Verra fourfold}";
    texDescr = texDescr | newline | "\\\\&\\text{of discriminant }" | (texMath d) | " = -\\det" | (texMath M);
    texDescr = texDescr | newline | "\\\\&\\text{containing a }" | texS;
    if S.cache#?"PlaneRepresentation" then (
        (D0,M0) := S.cache#"PlaneRepresentation";
        netDescr = netDescr || ("whose projection to PP^2 x PP^2 has plane representation " | planeRepresentationString(D0,M0));
        texDescr = texDescr | newline | "\\\\&\\text{whose projection to }\\mathbb{P}^2\\times\\mathbb{P}^2\\text{ has plane representation }" | planeRepresentationTeX(D0,M0);
    );
    (c,a) := (M_(0,3),M_(2,3));
    sec := c == 1 or a == 1;
    meets := (n,i) -> if n == 0 then "does not meet the generic fiber of the " | i | " one" else "meets the generic fiber of the " | i | " one in " | (toString n) | " points";
    secDescr := if c == 1 and a == 1 then "The surface is a rational section of both quadric fibrations"
                else if c == 1 then "The surface is a rational section of the first quadric fibration and " | meets(a,"second")
                else if a == 1 then "The surface is a rational section of the second quadric fibration and " | meets(c,"first")
                else "The surface meets the generic fibers of the two quadric fibrations in " | (toString c) | " and " | (toString a) | " points, respectively";
    (symb,texSymb) := if sec then ("★ ","\\star\\ ") else ("☆ ","\\not\\star\\ ");
    netDescr = netDescr || (symb | secDescr);
    texDescr = texDescr | newline | "\\\\&" | texSymb | "\\text{" | secDescr | "}";
    if sec then (
        (idX,texIdX) := if fourfoldID X =!= null then ("   {ID: " | (toString fourfoldID X) | "}","\\quad\\{ID: " | (toString fourfoldID X) | "\\}") else ("","");
        netDescr = netDescr || ((computationStatusLog X) | idX);
        texDescr = texDescr | newline | "\\\\&" | computationStatusLogTeX X | "\\text{" | texIdX | "}";
    );
    if computationStatus X >= 1 then (
        (netMirror,texMirror) := describeMirrorFourfoldAndK3 X;
        netDescr = netDescr || netMirror;
        texDescr = texDescr | newline | "\\\\" | texMirror;
    );
    if X.cache#?(S,"parameterCount") then (
        (w,xyz) := X.cache#(S,"parameterCount");
        (x,y,z) := xyz;
        if w =!= 45 - (y+(x-1)-z) then error "internal error encountered";
        netDescr = netDescr || ("Parameter count: " | (toString w) | " = 45 - (" | (toString y) | " + " | (toString(x-1)) | " - " | (toString z) | ")");
        texDescr = texDescr | newline | "\\\\&\\text{Parameter count: }" | (texMath w) | " = 45 - (" | (texMath y) | " + " | (texMath(x-1)) | " - " | (texMath z) | ")";
    );
    if X.cache#?"CustomData" then netDescr = netDescr || (toString X.cache#"CustomData");
    netTexMath(netDescr,texDescr | "\\end{aligned}")
);

shortDescriptionFourfold (VerraFourfold,Boolean) := (X,UseAttribute) -> (
    if UseAttribute and hasAttribute(X,ReverseDictionary) then return toString getAttribute(X,ReverseDictionary);
    "Verra fourfold of discriminant " | (toString discriminant X)
);

shortDescriptionFourfoldTeX (VerraFourfold,Boolean) := (X,UseAttribute) -> (
    if UseAttribute and hasAttribute(X,ReverseDictionary) then return shortTeX texMath getAttribute(X,ReverseDictionary);
    shortTeX("\\text{Verra fourfold of discriminant }" | (texMath discriminant X))
);

-- intersection matrix of <h1^2,h1*h2,h2^2,S>, where h1, h2 come from the two factors of PP^2 x PP^2; S^2 is given by the double
-- point formula, with c(T_X) = (1+h1)^3*(1+h2)^3*(1+h1+h2)/(1+2*h1+2*h2), so that c_1(T_X) = 2*(h1+h2) and c_2(T_X) = 2*h1^2+7*h1*h2+2*h2^2
discriminant VerraFourfold := o -> X -> (
    S := surface X;
    if X.cache#?(S,"discriminantFourfold") then return last X.cache#(S,"discriminantFourfold");
    (h1,h2) := quadricFibrations X;
    c := degree(S * h1^* point target h1);
    a := degree(S * h2^* point target h2);
    b := degree(S * h1^* random(1,0_(target h1)) * h2^* random(1,0_(target h2)));
    HS2 := degree S;
    KSHS := 2*(sectionalGenus S)-2-HS2;
    chiOS := euler hilbertPolynomial S;
    c2TS := eulerCharacteristic(S,Algorithm=>if o.Algorithm === "Poisson" then null else o.Algorithm);
    KS2 := 12*chiOS-c2TS;
    n := if S.cache#?"FiniteNumberOfNodes" or S.cache#?"singularLocus" or S.cache#?"nonSaturatedSingularLocus" or (S.cache#?"fitVariety" and (S.cache#"fitVariety").cache#?"nonSaturatedSingularLocus") then numberNodes S else 0;
    S2 := 2*a + 7*b + 2*c + 2*KSHS + KS2 - c2TS + 2*n;
    M := X.cache#(S,"LatticeIntersectionMatrix") = matrix{{0,0,2,c},{0,2,0,b},{2,0,0,a},{c,b,a,S2}};
    d := - det M;
    if S.cache#?"FiniteNumberOfNodes" then X.cache#(S,"discriminantFourfold") = (S2,d);
    d
);

recognizeVerraFourfold = X -> (
    discriminant X;
    M := X.cache#(surface X,"LatticeIntersectionMatrix");
    invX := (toSequence flatten entries M) | (verraSearchInvariants X);
    if invX === (0,0,2,1,0,2,0,2,2,0,0,0,1,2,0,4,{0, 1},2,5,1,1,7,39,{({1},4), ({2},5)},{{({0, 1},1), ({2, 1},1)}, {({2, 2},1)}}) then return "VERRA-V1-1";
    if invX === (0,0,2,1,0,2,0,1,2,0,0,0,1,1,0,3,{0, 1},1,3,0,1,4,43,{({1},5), ({2},3)},{{({0, 1},1), ({1, 1},1)}, {({1, 2},1)}}) then return "VERRA-V1-2";
    if invX === (0,0,2,0,0,2,0,3,2,0,0,1,0,3,1,7,{0, 1},3,7,2,1,9,35,{({1},3), ({2},8)},{{({0, 1},1), ({3, 1},1)}, {({3, 2},1)}}) then return "VERRA-V1-3";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,2,1,3,2,9,{1, 2},3,9,3,1,10,31,{({1},2), ({2},12)},{{({1, 1},1), ({1, 2},1)}, {({2, 3},1)}}) then return "VERRA-V1-4";
    if invX === (0,0,2,1,0,2,0,2,2,0,0,1,1,2,1,6,{1, 1},2,6,1,1,6,36,{({1},3), ({2},9)},{{({1, 1},2)}, {({2, 2},1)}}) then return "VERRA-V1-5";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,1,1,4,1,12,{1, 1},4,10,3,1,10,28,{({1},1), ({2},18)},{{({1, 1},1), ({1, 3},1), ({2, 2},1), ({3, 1},1)}, {({2, 3},2), ({3, 2},2)}, {({3, 3},1)}}) then return "VERRA-V1-6";
    if invX === (0,0,2,1,0,2,0,1,2,0,0,1,1,1,1,5,{1, 1},1,4,0,1,3,40,{({1},4), ({2},6)},{{({1, 1},3)}, {({1, 2},1), ({2, 1},1)}}) then return "VERRA-V1-7";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,1,1,3,1,9,{1, 1},3,8,2,1,8,32,{({1},2), ({2},13)},{{({1, 1},1), ({1, 2},1), ({2, 1},1)}, {({2, 2},2)}}) then return "VERRA-V1-8";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,3,1,3,3,11,{1, 3},3,10,3,1,9,28,{({1},1), ({2},18)},{{({1, 2},3)}, {({1, 3},1), ({2, 3},1)}}) then return "VERRA-V1-9";
    if invX === (0,0,2,3,0,2,0,5,2,0,0,1,3,5,1,19,{1, 3},5,14,4,1,10,18,{({2},18), ({3},6)},{{({1, 3},3), ({2, 2},2), ({4, 2},1)}, {({1, 4},1), ({2, 3},3), ({4, 3},2)}, {({4, 4},1)}}) then return "VERRA-V1-10";
    if invX === (0,0,2,1,0,2,0,2,2,0,0,0,1,2,0,6,{0, 1},2,5,0,1,4,37,{({1},3), ({2},10)},{{({0, 2},1), ({1, 1},2)}, {({1, 2},2)}}) then return "VERRA-V1-11";
    if invX === (0,0,2,1,0,2,0,2,2,0,0,2,1,2,2,8,{1, 2},2,7,1,1,5,33,{({1},2), ({2},14)},{{({1, 1},1), ({1, 2},2)}, {({1, 3},1), ({2, 2},1)}}) then return "VERRA-V1-12";
    if invX === (0,0,2,2,0,2,0,4,2,0,0,1,2,4,1,14,{1, 2},4,11,3,1,9,25,{({2},25)},{{({1, 2},2), ({2, 2},1), ({3, 1},1)}, {({2, 3},2), ({3, 2},2)}, {({3, 3},1)}}) then return "VERRA-V1-13";
    if invX === (0,0,2,0,0,2,0,4,2,0,0,1,0,4,1,12,{0, 1},4,9,3,1,10,31,{({1},3), ({2},4), ({3},9)},{{({0, 1},1), ({4, 1},1)}, {({4, 2},1)}}) then return "VERRA-V1-14";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,2,1,3,2,11,{1, 2},3,9,2,1,7,29,{({1},1), ({2},19)},{{({1, 2},3), ({2, 1},1)}, {({1, 3},1), ({2, 2},2)}}) then return "VERRA-V1-15";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,4,1,3,4,13,{1, 4},3,11,3,1,8,25,{({2},25)},{{({1, 2},2), ({1, 3},1)}, {({1, 4},1), ({2, 3},1)}}) then return "VERRA-V1-16";
    if invX === (0,0,2,1,0,2,0,5,2,0,0,4,1,5,4,21,{1, 4},5,15,4,1,9,15,{({2},15), ({3},13)},{{({1, 3},2), ({1, 4},1), ({2, 3},3), ({3, 2},1), ({4, 2},1)}, {({1, 5},1), ({2, 4},6), ({3, 3},3), ({4, 3},2)}, {({2, 5},2), ({3, 4},3), ({4, 4},1)}, {({3, 5},1)}}) then return "VERRA-V1-17";
    if invX === (0,0,2,1,0,2,0,2,2,0,0,3,1,2,3,10,{1, 3},2,8,1,1,4,30,{({1},1), ({2},20)},{{({1, 2},4)}, {({1, 3},2), ({2, 2},1)}}) then return "VERRA-V1-18";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,1,1,4,1,14,{1, 1},4,10,3,1,9,28,{({1},1), ({2},18)},{{({1, 2},2), ({2, 1},2)}, {({2, 2},3)}}) then return "VERRA-V1-19";
    if invX === (0,0,2,3,0,2,0,4,2,0,0,1,3,4,1,16,{1, 3},4,12,3,1,8,22,{({2},22), ({3},1)},{{({1, 2},1), ({1, 3},2), ({2, 2},1), ({3, 2},1)}, {({1, 4},1), ({2, 3},2), ({3, 3},2)}, {({3, 4},1)}}) then return "VERRA-V1-20";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,3,1,4,3,16,{1, 3},4,12,4,1,10,24,{({2},24)},{{({1, 2},1), ({1, 3},2), ({2, 2},2)}, {({1, 4},1), ({2, 3},4)}, {({2, 4},1)}}) then return "VERRA-V1-21";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,3,1,3,3,13,{1, 3},3,10,2,1,6,26,{({2},26)},{{({1, 2},2), ({1, 3},1), ({2, 2},1)}, {({1, 4},1), ({2, 3},3)}, {({2, 4},1)}}) then return "VERRA-V1-22";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,5,1,3,5,15,{1, 5},3,12,3,1,7,22,{({2},22)},{{({1, 2},1), ({1, 3},3)}, {({1, 4},2), ({2, 3},1)}}) then return "VERRA-V1-23";
    if invX === (0,0,2,1,0,2,0,5,2,0,0,1,1,5,1,19,{1, 1},5,12,4,1,10,24,{({2},24)},{{({1, 2},1), ({1, 3},1), ({2, 1},1), ({3, 1},1)}, {({2, 3},2), ({3, 2},2)}, {({3, 3},1)}}) then return "VERRA-V1-24";
    if invX === (0,0,2,1,0,2,0,2,2,0,0,4,1,2,4,12,{1, 4},2,9,1,1,3,27,{({2},27)},{{({1, 2},3)}, {({1, 4},1), ({2, 2},1)}}) then return "VERRA-V1-25";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,2,1,4,2,16,{1, 2},4,11,3,1,8,25,{({2},25)},{{({1, 2},1), ({1, 3},2), ({2, 2},3), ({3, 1},1)}, {({1, 4},1), ({2, 3},6), ({3, 2},3)}, {({2, 4},2), ({3, 3},3)}, {({3, 4},1)}}) then return "VERRA-V1-26";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,4,1,4,4,18,{1, 4},4,13,3,1,7,19,{({2},19), ({3},3)},{{({1, 3},4), ({2, 2},1), ({3, 2},1)}, {({1, 4},2), ({2, 3},2), ({3, 3},2)}, {({3, 4},1)}}) then return "VERRA-V1-27";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,4,1,4,4,18,{1, 4},4,13,4,1,9,21,{({2},21), ({3},1)},{{({1, 3},4), ({2, 2},2)}, {({1, 4},2), ({2, 3},4)}, {({2, 4},1)}}) then return "VERRA-V1-28";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,6,1,4,6,20,{1, 6},4,15,5,1,10,17,{({2},17), ({3},5)},{{({1, 3},3), ({2, 3},1)}, {({1, 5},1), ({2, 4},3)}, {({2, 5},1)}}) then return "VERRA-V1-29";
    if invX === (0,0,2,2,0,2,0,6,2,0,0,1,2,6,1,26,{1, 2},6,15,5,1,10,17,{({2},17), ({3},5)},{{({1, 3},1), ({1, 4},2), ({2, 2},2), ({2, 3},1), ({3, 2},1), ({4, 2},1), ({5, 1},1)}, {({1, 5},1), ({2, 3},1), ({2, 4},5), ({3, 3},3), ({4, 3},2), ({5, 2},3)}, {({2, 5},2), ({3, 4},3), ({4, 4},1), ({5, 3},3)}, {({3, 5},1), ({5, 4},1)}}) then return "VERRA-V1-30";
    if invX === (0,0,2,1,0,2,0,6,2,0,0,2,1,6,2,26,{1, 2},6,15,5,1,10,17,{({2},17)},{{({1, 3},2), ({2, 2},1), ({3, 2},3), ({5, 1},1)}, {({2, 4},2), ({3, 3},6), ({5, 2},3)}, {({3, 4},3), ({5, 3},3)}, {({5, 4},1)}}) then return "VERRA-V1-31";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,0,1,4,0,14,{0, 1},4,9,2,1,7,29,{({1},1), ({2},19)},{{({0, 2},1), ({2, 1},2)}, {({2, 2},2)}}) then return "VERRA-V1-32";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,4,1,3,4,15,{1, 4},3,11,2,1,5,23,{({2},23)},{{({1, 2},1), ({1, 3},3), ({2, 2},1)}, {({1, 4},2), ({2, 3},3)}, {({2, 4},1)}}) then return "VERRA-V1-33";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,6,1,3,6,17,{1, 6},3,13,3,1,6,19,{({2},19), ({3},2)},{{({1, 3},5)}, {({1, 4},3), ({2, 3},1)}}) then return "VERRA-V1-34";
    if invX === (0,0,2,2,0,2,0,5,2,0,0,1,2,5,1,21,{1, 2},5,13,4,1,9,21,{({2},21)},{{({1, 3},3), ({2, 2},3), ({3, 2},1), ({4, 1},1)}, {({1, 4},1), ({2, 3},5), ({3, 3},2), ({4, 2},3)}, {({2, 4},1), ({3, 4},1), ({4, 3},3)}, {({4, 4},1)}}) then return "VERRA-V1-35";
    if invX === (0,0,2,1,0,2,0,5,2,0,0,4,1,5,4,23,{1, 4},5,15,5,1,10,17,{({2},17), ({3},4)},{{({1, 3},2), ({1, 4},1), ({2, 3},3), ({3, 2},2)}, {({1, 5},1), ({2, 4},6), ({3, 3},5)}, {({2, 5},2), ({3, 4},4)}, {({3, 5},1)}}) then return "VERRA-V1-36";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,3,1,4,3,18,{1, 3},4,12,3,1,7,22,{({2},22), ({3},1)},{{({1, 3},4), ({2, 2},3)}, {({1, 4},2), ({2, 3},6)}, {({2, 4},2)}}) then return "VERRA-V1-37";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,5,1,4,5,20,{1, 5},4,14,3,1,6,16,{({2},16), ({3},8)},{{({1, 3},3), ({2, 3},1), ({3, 3},1), ({4, 2},1)}, {({1, 5},1), ({2, 4},3), ({3, 4},2), ({4, 3},3)}, {({2, 5},1), ({3, 5},1), ({4, 4},3)}, {({4, 5},1)}}) then return "VERRA-V1-38";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,5,1,4,5,20,{1, 5},4,14,4,1,8,18,{({2},18), ({3},3)},{{({1, 3},3), ({2, 3},2), ({3, 2},1)}, {({1, 5},1), ({2, 4},5), ({3, 3},3)}, {({2, 5},2), ({3, 4},3)}, {({3, 5},1)}}) then return "VERRA-V1-39";
    if invX === (0,0,2,1,0,2,0,6,2,0,0,1,1,6,1,26,{1, 1},6,14,5,1,10,20,{({2},20)},{{({1, 3},2), ({2, 2},3), ({3, 1},2)}, {({2, 3},4), ({3, 2},4)}, {({3, 3},2)}}) then return "VERRA-V1-40";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,5,1,3,5,17,{1, 5},3,12,2,1,4,20,{({2},20), ({3},2)},{{({1, 3},5), ({2, 2},1)}, {({1, 4},3), ({2, 3},3)}, {({2, 4},1)}}) then return "VERRA-V1-41";
    if invX === (0,0,2,1,0,2,0,5,2,0,0,1,1,5,1,21,{1, 1},5,12,4,1,9,24,{({2},24)},{{({1, 3},3), ({2, 2},5), ({3, 1},3)}, {({1, 4},1), ({2, 3},9), ({3, 2},9), ({4, 1},1)}, {({2, 4},3), ({3, 3},9), ({4, 2},3)}, {({3, 4},3), ({4, 3},3)}, {({4, 4},1)}}) then return "VERRA-V1-42";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,7,1,3,7,19,{1, 7},3,14,3,1,5,16,{({2},16), ({3},15)},{{({1, 3},4)}, {({1, 4},1), ({1, 5},1), ({2, 3},1)}}) then return "VERRA-V1-43";
    if invX === (0,0,2,3,0,2,0,5,2,0,0,1,3,5,1,23,{1, 3},5,14,4,1,8,18,{({2},18), ({3},2)},{{({1, 3},2), ({1, 4},1), ({2, 2},1), ({2, 3},1), ({3, 2},2)}, {({1, 5},1), ({2, 4},5), ({3, 3},5)}, {({2, 5},2), ({3, 4},4)}, {({3, 5},1)}}) then return "VERRA-V1-44";
    if invX === (0,0,2,1,0,2,0,5,2,0,0,3,1,5,3,23,{1, 3},5,14,5,1,10,20,{({2},20)},{{({1, 3},2), ({1, 4},1), ({2, 2},2), ({2, 3},1), ({3, 2},1)}, {({1, 5},1), ({2, 3},2), ({2, 4},4), ({3, 3},3)}, {({2, 5},2), ({3, 4},3)}, {({3, 5},1)}}) then return "VERRA-V1-45";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,4,1,4,4,20,{1, 4},4,13,3,1,6,19,{({2},19), ({3},3)},{{({1, 3},3), ({2, 3},3), ({3, 2},3)}, {({1, 5},1), ({2, 4},7), ({3, 3},9), ({4, 2},1)}, {({2, 5},3), ({3, 4},9), ({4, 3},3)}, {({3, 5},3), ({4, 4},3)}, {({4, 5},1)}}) then return "VERRA-V1-46";
    if invX === (0,0,2,1,0,2,0,4,2,0,0,6,1,4,6,22,{1, 6},4,15,4,1,7,15,{({2},15), ({3},13)},{{({1, 3},2), ({1, 4},2), ({2, 3},2)}, {({1, 5},2), ({2, 4},5)}, {({2, 5},2)}}) then return "VERRA-V1-47";
    if invX === (0,0,2,2,0,2,0,6,2,0,0,1,2,6,1,28,{1, 2},6,15,5,1,9,17,{({2},17)},{{({1, 3},1), ({1, 4},2), ({2, 3},5), ({3, 2},5), ({5, 1},1)}, {({1, 5},1), ({2, 4},9), ({3, 3},13), ({4, 2},1), ({5, 2},3)}, {({2, 5},3), ({3, 4},11), ({4, 3},3), ({5, 3},3)}, {({3, 5},3), ({4, 4},3), ({5, 4},1)}, {({4, 5},1)}}) then return "VERRA-V1-48";
    if invX === (0,0,2,1,0,2,0,3,2,0,0,8,1,3,8,21,{1, 8},3,15,3,1,4,13,{({2},13), ({3},30)},{{({1, 3},3), ({1, 4},1)}, {({1, 5},2), ({2, 3},1)}}) then return "VERRA-V1-49";
    if invX === (0,0,2,1,0,2,0,5,2,0,0,4,1,5,4,25,{1, 4},5,15,5,1,9,17,{({2},17), ({3},4)},{{({1, 3},1), ({1, 4},3), ({2, 3},5), ({3, 2},2)}, {({1, 5},2), ({2, 4},10), ({3, 3},6)}, {({2, 5},4), ({3, 4},6)}, {({3, 5},2)}}) then return "VERRA-V1-50";
    if invX === (0,0,2,1,0,2,0,5,2,0,0,4,1,5,4,25,{1, 4},5,15,4,1,7,15,{({2},15), ({3},6)},{{({1, 3},1), ({1, 4},3), ({2, 3},4), ({3, 2},1), ({4, 2},1)}, {({1, 5},2), ({2, 4},8), ({3, 3},2), ({4, 3},3)}, {({2, 5},3), ({3, 4},1), ({4, 4},3)}, {({4, 5},1)}}) then return "VERRA-V1-51";
    "NotRecognized"
);

exampleVerraFourfold = method(TypicalValue => VerraFourfold, Options => {InputCheck => 1, Verbose => true});
exampleVerraFourfold (ZZ,Ring) := o -> (i,K) -> (
    if not (1 <= i and i <= 51) then error "Verra example out of range: expected an integer between 1 and 51";
    L := {null,
"{[1,2], 4:(0,1)}",
"{[1,1], (0,1)}",
"{[1,3], (1,0), (0,2), 4:(0,1)}",
"{[1,3], 7:(0,1)}",
"{[1,2], 3:(0,1)}",
"{[2,3], (1,2), 2:(1,0), 4:(0,1)}",
"{[1,1]}",
"{[1,3], (0,2), 4:(0,1)}",
"{[1,3], 6:(0,1)}",
"{[2,4], (1,3), 6:(0,1)}",
"{[1,2], (0,2)}",
"{[1,2], 2:(0,1)}",
"{[2,3], (1,2), (1,0), 4:(0,1)}",
"{[1,4], (1,0), 3:(0,2), 3:(0,1)}",
"{[1,3], (0,2), 3:(0,1)}",
"{[1,3], 5:(0,1)}",
"{[2,4], (1,3), 2:(1,0), 3:(0,1)}",
"{[1,2], (0,1)}",
"{[1,4], 3:(0,2), 3:(0,1)}",
"{[2,3], (1,2), 4:(0,1)}",
"{[1,4], 2:(0,2), 5:(0,1)}",
"{[1,3], (0,2), 2:(0,1)}",
"{[1,3], 4:(0,1)}",
"{[2,3], (1,1), 2:(1,0), (0,2), 3:(0,1)}",
"{[1,2]}",
"{[1,4], 3:(0,2), 2:(0,1)}",
"{[2,3], (1,2), 2:(1,0), (0,1)}",
"{[1,4], 2:(0,2), 4:(0,1)}",
"{[1,4], (0,2), 6:(0,1)}",
"{[2,3], 2:(1,0), (0,2), 4:(0,1)}",
"{[2,3], 3:(1,0), (0,2), 3:(0,1)}",
"{[1,4], 4:(0,2)}",
"{[1,3], (0,2), (0,1)}",
"{[1,3], 3:(0,1)}",
"{[2,3], (1,1), (1,0), (0,2), 3:(0,1)}",
"{[2,3], (1,1), 2:(1,0), 4:(0,1)}",
"{[1,4], 3:(0,2), (0,1)}",
"{[2,3], (1,2), 2:(1,0)}",
"{[1,4], 2:(0,2), 3:(0,1)}",
"{[2,4], 2:(1,1), (1,0), 3:(0,2), (0,1)}",
"{[1,3], (0,2)}",
"{[1,5], 6:(0,2)}",
"{[1,3], 2:(0,1)}",
"{[2,3], (1,1), (0,2), 3:(0,1)}",
"{[1,5], 5:(0,2), 2:(0,1)}",
"{[1,4], 3:(0,2)}",
"{[1,4], 2:(0,2), 2:(0,1)}",
"{[2,4], 2:(1,1), 3:(0,2), (0,1)}",
"{[1,3], (0,1)}",
"{[1,5], 5:(0,2), (0,1)}",
"{[2,3], (1,1), 2:(1,0), (0,2)}"};
    if o.Verbose then << "-- constructing example n. " << i << ", specialFourfold surface " << (L_i) << endl;
    verraFourfold(surface(value L_i,K),InputCheck=>o.InputCheck,Verbose=>o.Verbose)
);

------------------------------------------------------------------------
--------------------------- Parameter count ----------------------------
------------------------------------------------------------------------

-- the forms u, v, s of degrees d1, d2, d1+d2 on PP^2 such that the parametrization of S is given by (u_i*v_j,s) in the coordinates
-- (entries of matrixOfConeOverP2xP2, x_k) of PP^9, where x_k does not vanish at the vertex, together with the base points and their
-- multiplicities, checked against the plane representation
planeRepresentationOfLift = X -> (
    S := surface X;
    if not (S.cache#?"PlaneRepresentation" and S.cache#?"rationalParametrization") then return;
    (D,M) := S.cache#"PlaneRepresentation";
    V := ambientFivefold X;
    F := matrix parametrize S;
    R := ring F;
    if not (numgens R == 3 and numColumns F == 10) then return;
    pull := map(R,ring ambient V,F);
    P := entries pull matrixOfConeOverP2xP2 V;
    i0 := position(P,row -> any(row,f -> f != 0));
    v := apply(P_i0,f -> f // gcd P_i0);
    j0 := position(v,f -> f != 0);
    u := apply(P,row -> row_j0 // v_j0);
    if any(3,i -> any(3,j -> P_i_j != u_i * v_j)) then error "internal error encountered: unable to recover the plane representation from the parametrization of the surface";
    (du,dv) := (first degree first select(u,f -> f != 0),first degree first select(v,f -> f != 0));
    if (du,dv) =!= D then (
        if (dv,du) =!= D then error "the parametrization of the surface does not agree with its plane representation";
        (D,M) = ((du,dv),apply(M,reverse));
    );
    k := position(toList coordinates vertexOfConeOverP2xP2 V,t -> t != 0);
    s := F_(0,k);
    if s != 0 and first degree s != du + dv then error "the parametrization of the surface does not agree with its plane representation";
    pts := unique flatten apply({u,v},w -> apply(decompose projectiveVariety ideal w,p -> (
        if not (dim p == 0 and degree p == 1) then error "expected rational base points of the plane representation";
        c := toList coordinates p;
        apply(c,t -> t / c_(position(c,t -> t != 0)))
    )));
    charts := apply(pts,p -> (
        i := position(p,t -> t != 0);
        map(R,R,apply(3,j -> if j == i then 1_R else R_j + p_j))
    ));
    ord := (tr,w) -> min flatten apply(select(w,f -> f != 0),f -> apply(exponents tr f,sum));
    mults := apply(charts,tr -> (ord(tr,u),ord(tr,v)));
    if sort mults =!= sort M then (
        if D_0 == D_1 and sort mults === sort apply(M,reverse) then M = apply(M,reverse) else error "the base points of the parametrization of the surface do not agree with its plane representation";
    );
    scan(charts,tr -> scan({u,v},w -> (
        m := ord(tr,w);
        if m > 0 and first degree gcd apply(w,f -> part(m,tr f)) > 0 then error "the parametrization of the surface has infinitely near base points";
    )));
    if degree S != (du + dv)^2 - sum(mults,m -> (m_0 + m_1)^2) then error "the parametrization of the surface is not birational, or has unexpected base points";
    (R,D,u,v,s,pts,mults,charts,pull,k)
);

-- (n1,n2,h0), where n1 is the dimension of the family of surfaces in the cone with the same plane representation as S, computed from the
-- tangent space to the space of plane representations with moving base points modulo PGL(3) and the two rescalings, n2 is the
-- dimension of the tangent space at S to the subfamily of surfaces contained in X, and h0 is the dimension of the space of plane curves
-- of degree 2*(d1+d2) with multiplicities 2*(m+m') at the base points, which contains the pullback of H^0(O_S(2))
dimensionsOfFamilyOfLifts = X -> (
    L := planeRepresentationOfLift X;
    if L === null then return;
    (R,D,u,v,s,pts,mults,charts,pull,k) := L;
    local m; local loc; local tm; local x; local y; local i;
    K := coefficientRing R;
    h := D_0 + D_1;
    mons := apply({D_0,D_0,D_0,D_1,D_1,D_1,h},d -> flatten entries basis(d,R));
    offsets := apply(7,j -> sum(take(mons,j),length));
    nCoeff := sum(mons,length);
    nCols := nCoeff + 2 * #pts;
    jets := flatten flatten flatten for p to #pts-1 list (
        loc = apply(u | v | {s},f -> (charts_p) f);
        tm = apply(mons,l -> apply(l,f -> (charts_p) f));
        i = position(pts_p,t -> t != 0);
        (x,y) = toSequence drop(gens R,{i,i});
        for j to 6 list (
            m = if j < 3 then first mults_p else if j < 6 then last mults_p else sum toList mults_p;
            for t to m-1 list for a to t list (
                if coefficient(x^a * y^(t-a),loc_j) != 0 then error "internal error encountered: unexpected base multiplicities";
                toList(offsets_j : 0_K) | apply(tm_j,f -> coefficient(x^a * y^(t-a),f)) | toList(nCoeff - offsets_j - #(mons_j) + 2*p : 0_K)
                | {(a+1) * coefficient(x^(a+1) * y^(t-a),loc_j),(t-a+1) * coefficient(x^a * y^(t-a+1),loc_j)} | toList(2*(#pts-p-1) : 0_K)
            )
        )
    );
    J := if #jets == 0 then map(K^0,K^nCols,0) else matrix(K,jets);
    if rank J != numRows J then error "the base points impose dependent conditions on the plane representation; use the general method with parameterCount(new HodgeSpecialFourfold from X)";
    V := ambientFivefold X;
    A := ring ambient V;
    q := first quadricSectionOfConeOverP2xP2 X;
    C := sub(jacobian matrix{flatten entries matrixOfConeOverP2xP2 V | {A_k}},K);
    grad := flatten entries(sub(inverse C,R) * pull jacobian matrix{{q}});
    wts := apply(3,i -> sum(3,j -> v_j * grad_(3*i+j))) | apply(3,j -> sum(3,i -> u_i * grad_(3*i+j))) | {grad_9};
    Q := sub(last coefficients(matrix{flatten apply(7,j -> apply(mons_j,f -> f * wts_j))},Monomials=>basis(2*h,R)),K);
    Q = Q | map(K^(numRows Q),K^(2 * #pts),0);
    mons2 := flatten entries basis(2*h,R);
    W := flatten flatten for p to #pts-1 list (
        tm = apply(mons2,f -> (charts_p) f);
        i = position(pts_p,t -> t != 0);
        (x,y) = toSequence drop(gens R,{i,i});
        for t to 2 * (sum toList mults_p) - 1 list for a to t list apply(tm,f -> coefficient(x^a * y^(t-a),f))
    );
    h0 := #mons2 - (if #W == 0 then 0 else rank matrix(K,W));
    (nCols - numRows J - 10,nCols - rank(J || Q) - 10,h0)
);

parameterCount VerraFourfold := o -> X -> (
    S := surface X;
    if (not o.Verbose) and X.cache#?(S,"parameterCount") then return X.cache#(S,"parameterCount");
    n := dimensionsOfFamilyOfLifts X;
    if n === null then return ((lookup(parameterCount,HodgeSpecialFourfold)) o) X;
    (n1,n2,h0) := n;
    Y := ambientFivefold X;
    if o.Verbose then (
        << "-- S: " << net(? S) << endl;
        << "-- X: " << net(? projectiveVariety ring X) << endl;
        << "-- Y: cone over PP^2 x PP^2 containing X" << endl;
        << "-- S is the lift of a surface in PP^2 x PP^2 with plane representation " << planeRepresentationString S.cache#"PlaneRepresentation" << endl;
        << "-- dimension of the family of surfaces in Y with the same plane representation: " << n1 << endl << flush;
    );
    m := numgens ambient target map X;
    Amb := rank HH^0 OO_(variety Y)(2);
    if m != Amb - h0 then error "condition not satisfied: h^1(I_{S,Y}(2)) = 0";
    w := Amb - 1 - (n1 + m - 1 - n2);
    if o.Verbose then (
        << "-- h^0(I_{S,Y}(2)) = " << m << " = h^0(O_Y(2)) - h^0(O_S(2)), that is, h^1(I_{S,Y}(2)) = 0;" << endl;
        << "-- in particular, h^0(I_{S,Y}(2)) is minimal" << endl;
        << "-- dimension of the family + " << (m-1) << " = " << (n1 + m - 1) << endl;
        << "-- dimension of the tangent space to the subfamily of surfaces contained in X: " << n2 << endl;
        << "-- dim{[X] : S' ⊂ X ⊂ Y, S' in the family} >= " << (n1 + m - 1 - n2) << endl;
        << "-- dim P(H^0(O_Y(2))) = " << (Amb - 1) << endl;
        << "-- codim{[X] : S' ⊂ X ⊂ Y, S' in the family} <= " << w << endl;
    );
    if X.cache#?(S,"parameterCount") and X.cache#(S,"parameterCount") =!= (w,(m,n1,n2)) then (
        << "-- warning: the cached parameter count " << toString X.cache#(S,"parameterCount") << " differs from the one obtained from the plane representation, " << toString(w,(m,n1,n2)) << "; the cached value is kept" << endl;
        return X.cache#(S,"parameterCount");
    );
    X.cache#(S,"parameterCount") = (w,(m,n1,n2))
);

------------------------------------------------------------------------
--------------- Surfaces in PP^2 x PP^2 and discovery ------------------
------------------------------------------------------------------------

-- plane representation (D,M), D = (d1,d2), M = {(m_1,m'_1),...,(m_r,m'_r)}: the image T of PP^2 via the linear systems of curves
-- of degrees d1 and d2 with multiplicities m_j and m'_j at r general points; (a,b,c) is the multidegree a*T_0^2 + b*T_0*T_1 + c*T_1^2
-- of T, g its expected sectional genus, h1 and h2 the expected dimensions of the linear systems, and delta is given by the
-- double point formula 2*delta = 2*a*c + b^2 - 3*b - 6*g + 2*r
expectedInvariantsOfPlaneRepresentation = (D,M) -> (
    (d1,d2) := toSequence D;
    m1 := apply(M,first);
    m2 := apply(M,last);
    c := d1^2 - sum(m1,x -> x^2);
    a := d2^2 - sum(m2,x -> x^2);
    b := d1*d2 - sum(#M,j -> m1_j * m2_j);
    g := 1 + (a + 2*b + c - 3*(d1+d2) + sum m1 + sum m2)//2;
    h1 := binomial(d1+2,2) - sum(m1,x -> binomial(x+1,2));
    h2 := binomial(d2+2,2) - sum(m2,x -> binomial(x+1,2));
    delta := (2*a*c + b^2 - 3*b - 6*g + 2*(#M))//2;
    (a,b,c,g,h1,h2,delta)
);

planeRepresentationString = (D,M) -> (
    t := apply(rsort pairs tally M,(p,k) -> (toString p) | (if k > 1 then "^" | (toString k) else ""));
    "(" | (toString D_0) | "," | (toString D_1) | (if #t > 0 then "; " | (concatenate between(" ",t)) else "") | ")"
);

planeRepresentationTeX = (D,M) -> (
    t := apply(rsort pairs tally M,(p,k) -> "(" | (toString p_0) | "," | (toString p_1) | ")" | (if k > 1 then "^{" | (toString k) | "}" else ""));
    "(" | (toString D_0) | "," | (toString D_1) | (if #t > 0 then ";\\," | (concatenate between("\\,",t)) else "") | ")"
);

multidegreeOfSurfaceInPnxPm = T -> (
    M := multidegree T;
    (t,u) := toSequence gens ring M;
    (n,m) := toSequence shape T;
    (coefficient(t^n*u^(m-2),M),coefficient(t^(n-1)*u^(m-1),M),coefficient(t^(n-2)*u^m,M))
);

planeRepresentationInput = (D,M) -> "{[" | (toString D_0) | "," | (toString D_1) | "]" | (concatenate apply(rsort pairs tally M,(p,k) -> ", " | (if k > 1 then (toString k) | ":" else "") | (toString p))) | "}";

planeRepresentationMap = (D,M,K,nm) -> (
    if not (#D == 2 and all(D,d -> instance(d,ZZ) and d >= 1)) then error "expected a pair (d1,d2) of positive integers";
    if not all(M,p -> instance(p,Sequence) and #p == 2 and all(p,x -> instance(x,ZZ) and x >= 0)) then error "expected a list of pairs (m,m') of nonnegative integers";
    D = toSequence D;
    M = rsort select(toList M,p -> p != (0,0));
    P := PP_K^2;
    pts := apply(M,x -> point P);
    local B;
    F := apply(2,i -> (
        B = if #M == 0 then 0_P else ⋃ apply(#M,j -> (M_j)_i * pts_j);
        apply(nm_i+1,k -> (ideal random(D_i,B))_0)
    ));
    phi := (Hom(P,PP_K^nm)) F;
    phi.cache#"PlaneRepresentation" = (D,M);
    phi
);

surfaceInPnxPm = (D,M,K,nm) -> (
    phi := planeRepresentationMap(D,M,K,nm);
    (D,M) = phi.cache#"PlaneRepresentation";
    T := image phi;
    (a,b,c) := take(expectedInvariantsOfPlaneRepresentation(D,M),3);
    if dim T != 2 or multidegreeOfSurfaceInPnxPm T != (a,b,c) then error("the plane representation " | (planeRepresentationString(D,M)) | " does not give a surface birational to the blow-up of PP^2 with multidegree " | (toString(a,b,c)));
    T.cache#"rationalParametrization" = rationalMap(phi,T);
    T.cache#"PlaneRepresentation" = (D,M);
    T
);

-- invariants used to recognize duplicates: the multidegree of T = doubleCover(S) and the graded Betti numbers of T in the Cox ring
-- of PP^2 x PP^2, both up to swapping the factors (simultaneously), degree, sectional genus, chi(O_S) and Euler characteristic of S
-- (not computed if chi(O_S) < 1), number of quadrics containing S, and degrees of the generators of the ideal of S
verraSearchInvariants = X -> (
    S := surface X;
    if X.cache#?(S,"VerraSearchInvariants") then return X.cache#(S,"VerraSearchInvariants");
    T := (doubleCover(X,Verify=>false)) S;
    (a,b,c) := multidegreeOfSurfaceInPnxPm T;
    C := res ideal T;
    B := apply(length C,i -> sort pairs tally degrees C_(i+1));
    B' := apply(B,l -> sort apply(l,(d,n) -> (reverse d,n)));
    (ac,bT) := first sort {({a,c},B),({c,a},B')};
    chiOS := euler hilbertPolynomial S;
    e := if chiOS < 1 then null else eulerCharacteristic S;
    X.cache#(S,"VerraSearchInvariants") = (ac,b,degree S,sectionalGenus S,chiOS,e,#basisMem({2},S),degrees S,bT)
);

-- the Verra fourfold containing a lift of the surface given by a plane representation, or the reason for discarding it
examinePlaneRepresentation = (D,M,K) -> (
    phi := planeRepresentationMap(D,M,K,{2,2});
    S := liftOfSurfaceInP2xP2(phi,Verify=>true,RaiseError=>false);
    if instance(S,String) then return S;
    X := verraFourfold(S,InputCheck=>0);
    if dim singularLocus branchDivisor X != -1 then return "the Verra fourfold containing the surface is singular";
    X
);

-- search for special Verra fourfolds, adapted from the search for doubly special cubic fourfolds in DSCF.m2 (discoverCubicFourfoldsInC8)
-- with some improvements added later, such as examples stored in the archive
discoverVerraFourfolds = method(Options => {"MaxMultiplicity" => 3, "MaxDegree" => null, "MaxTime" => 300, "File" => null, "RationalSectionOnly" => false, "SmoothSurfacesOnly" => true});
discoverVerraFourfolds (ZZ,ZZ) := o -> (dmax,rmax) -> (
    local types; local M; local D; local X; local inv; local str; local loaded; local F;
    local a; local b; local c; local g; local h1; local h2; local delta; local desc;
    if o#"File" =!= null and (not instance(o#"File",String)) then error "option File expects a string";
    sectionOnly := o#"RationalSectionOnly";
    if not instance(sectionOnly,Boolean) then error "option RationalSectionOnly expects true or false";
    smoothOnly := o#"SmoothSurfacesOnly";
    if not instance(smoothOnly,Boolean) then error "option SmoothSurfacesOnly expects true or false";
    maxDeg := o#"MaxDegree";
    if not (maxDeg === null or instance(maxDeg,ZZ)) then error "option MaxDegree expects an integer";
    startTime := currentTime();
    runTime := () -> humanReadableSeconds(currentTime() - startTime);
    K := if PP.ring === null then ZZ/65521 else PP.ring;
    mmax := o#"MaxMultiplicity";
    V := first coneDiagramOverP2xP2 PP_K^{2,2};
    shared := apply({V,ideal V,vertexOfConeOverP2xP2 V,ideal vertexOfConeOverP2xP2 V,mapFromConeOverP2xP2 V},Z -> (Z.cache,keys Z.cache));
    known := for e in select(availableExamples(),e -> first e === 4) list (
        str = last e;
        loaded = (memoizeValues exampleMem)#?(str,4,false);
        inv = verraSearchInvariants example(str,4,Verbose=>false);
        if not loaded then (remove(memoizeValues exampleMem,(str,4,false)); remove(memoizeValues exampleMem,(str,4,true)));
        inv
    );
    L := flatten flatten for d1 from 1 to dmax list for d2 from d1 to dmax list (
        types = flatten table(min(mmax,d1)+1,min(mmax,d2)+1,(i,j) -> (i,j));
        for k in compositions(#types,rmax) list (
            M = rsort select(flatten apply(types,k,(p,n) -> toList(n:p)),p -> p != (0,0));
            (a,b,c,g,h1,h2,delta) = expectedInvariantsOfPlaneRepresentation((d1,d2),M);
            if h1 < 2 or h2 < 2 or a < 0 or c < 0 or a + 2*b + c <= 0 or delta < 0 then continue;
            if sectionOnly and a != 1 and c != 1 then continue;
            if maxDeg =!= null and a + 2*b + c > maxDeg then continue;
            (a + 2*b + c,#M,(d1,d2),M)
        )
    );
    L = apply(sort L,x -> (x_2,x_3));
    << "-- plane representations to examine: " << #L << endl;
    found := {};
    summary := {};
    for i to #L-1 do (
        (D,M) = L_i;
        << "-- [" << (i+1) << "/" << #L << "] plane representation " << planeRepresentationString(D,M) << endl;
        X = null;
        try (
            alarm o#"MaxTime";
            X = examinePlaneRepresentation(D,M,K);
            alarm 0;
        ) else (
            alarm 0;
            << "-- something went wrong, possible alarm triggered: " << humanReadableSeconds(o#"MaxTime") << endl;
        );
        scan(shared,(C,k) -> scan(keys C,j -> if not member(j,k) then remove(C,j)));
        if X === null then continue;
        if instance(X,String) then (<< "-- discarded: " << X << endl; continue);
        if smoothOnly and not (surface X).cache#?"FiniteNumberOfNodes" then (<< "-- discarded: the surface is not smooth (or its smoothness has not been verified)" << endl; continue);
        inv = verraSearchInvariants X;
        if member(inv,known) then (<< "-- fourfold not allowed: already in the local examples archive --" << endl; continue);
        known = append(known,inv);
        << endl << "--## NEW EXAMPLE FOUND ##-- " << endl;
        str = store X;
        found = append(found,str);
        desc = if (surface X).cache#?"FiniteNumberOfNodes" then net describe X else net(? surface X);
        summary = append(summary,((toString(#found)) | ") example(\"" | str | "\",4) obtained after " | runTime()) || ("verraFourfold surface " | (planeRepresentationInput(D,M))) || desc);
        << "verraFourfold surface " << planeRepresentationInput(D,M) << endl << desc << endl;
        << "-- number of distinct fourfolds found: " << #found << endl;
        << "-- elapsed time: " << runTime() << endl;
        if o#"File" =!= null then (
            F = openOut(o#"File" | ".txt");
            F << "-- File automatically generated by the function 'discoverVerraFourfolds' in SpecialFanoFourfolds.m2, date: " << get "!date";
            F << "-- discoverVerraFourfolds(" << dmax << "," << rmax << ",\"MaxMultiplicity\"=>" << mmax << ",\"MaxDegree\"=>" << toString maxDeg << ",\"MaxTime\"=>" << o#"MaxTime" << ",\"RationalSectionOnly\"=>" << toString sectionOnly << ",\"SmoothSurfacesOnly\"=>" << toString smoothOnly << ")" << endl;
            F << "Time to reach last fourfold in list: " << runTime() << endl;
            F << "Number of distinct fourfolds found: " << #found << endl << endl << "Summary:" << endl;
            scan(summary,e -> F << e << endl << endl);
            close F;
        );
    );
    << "-- SEARCH FINISHED with " << #found << " new examples" << endl;
    found
);
