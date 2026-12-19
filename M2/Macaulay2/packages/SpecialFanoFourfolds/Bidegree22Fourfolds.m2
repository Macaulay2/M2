------------------------------------------------------------------------
--------- Hypersurfaces of bidegree (2,2) in PP^2 x PP^3 ---------------
------------------------------------------------------------------------

Bidegree22Fourfold = new Type of HodgeSpecialFourfold;

globalAssignment Bidegree22Fourfold;

Bidegree22Fourfold.synonym = "hypersurface of bidegree (2,2) in PP^2 x PP^3";

bidegree22Fourfold = method(TypicalValue => Bidegree22Fourfold, Options => {InputCheck => 1, Verbose => false});

bidegree22Fourfold (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := o -> (S,X,V) -> (
    if instance(X,HodgeSpecialFourfold) then X = projectiveVariety ring X;
    if not (ring ideal S === ring ideal X and ring ideal X === ring ideal V) then error "expected varieties in the same ambient space";
    if dim S != 2 then error "expected a surface";
    if not (dim ambient V == 11 and dim V == 5 and degree V == 10 and degrees V == {({2},18)} and dim X == 4 and degrees X == {({2},19)} and isSubset(X,V)) then error "expected a quadric section of a Segre embedding of PP^2 x PP^3 in PP^11";
    i := o.InputCheck;
    if not(instance(i,ZZ) and i >= -1) then error inputCheckMessage;
    if i >= 0 then (
        if not isSubset(S,X) then error "the given surface is not contained in the fourfold";
        isomorphismWithP2xP3 V;
    );
    if not V.cache#?"singularLocus" then V.cache#"singularLocus" = 0_V;
    Fourfold := new Bidegree22Fourfold from X;
    if Fourfold#?"SurfaceContainedInTheFourfold" then Fourfold#"SurfaceContainedInTheFourfold" = prepend(S,Fourfold#"SurfaceContainedInTheFourfold") else Fourfold#"SurfaceContainedInTheFourfold" = {S};
    X.cache#"AmbientFivefold" = V;
    if i >= 1 then (
        if dim singularLocus target toP2xP3 Fourfold != -1 then error "expected a smooth fourfold";
        X.cache#"singularLocus" = 0_X;
    );
    if i >= 2 then (
        if dim singularLocus((toP2xP3 Fourfold) S) != -1 then error "expected a smooth surface";
        S.cache#"singularLocus" = 0_S;
        if o.Verbose then <<"-- smoothness of the surface verified (assuming equidimensionality)"<<endl;
    );
    if i >= 4 then (
        if S != top S then error "expected an irreducible reduced surface";
        if o.Verbose then <<"-- equidimensionality of the surface verified"<<endl;
    );
    Fourfold
);

bidegree22Fourfold (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := o -> (S,X) -> (
    if not (dim ambient X == 11 and dim X == 4 and degrees X == {({2},19)}) then error "expected a quadric section of a Segre embedding of PP^2 x PP^3 in PP^11";
    V := if X.cache#?"AmbientFivefold" then X.cache#"AmbientFivefold" else varietyDefinedBylinearSyzygies X;
    bidegree22Fourfold(S,X,V,InputCheck=>o.InputCheck,Verbose=>o.Verbose)
);

bidegree22Fourfold (MultiprojectiveVariety,MultiprojectiveVariety) := o -> (S,X) -> (
    if not (shape S === {2,3} and ring ideal S === ring ideal X) then error "expected a surface and a hypersurface of bidegree (2,2) in the same PP^2 x PP^3, or a surface and a fourfold in PP^11";
    if not (dim X == 4 and degrees X == {({2,2},1)}) then error "expected a hypersurface of bidegree (2,2) in PP^2 x PP^3";
    if dim S != 2 then error "expected a surface";
    if not(instance(o.InputCheck,ZZ) and o.InputCheck >= -1) then error inputCheckMessage;
    if o.InputCheck >= 0 and not isSubset(S,X) then error "the given surface is not contained in the fourfold";
    s := segreDiagramP2xP3 ambient X;
    V := target s;
    X' := s X;
    S' := s S;
    if S.cache#?"PlaneRepresentation" then S'.cache#"PlaneRepresentation" = S.cache#"PlaneRepresentation";
    if S.cache#?"rationalParametrization" then S'.cache#"rationalParametrization" = rationalMap((parametrize S) * s,S');
    if S.cache#?"euler" then S'.cache#"euler" = S.cache#"euler";
    if S.cache#?"FiniteNumberOfNodes" then S'.cache#"FiniteNumberOfNodes" = S.cache#"FiniteNumberOfNodes";
    if S.cache#?"singularLocus" and dim S.cache#"singularLocus" == -1 then S'.cache#"singularLocus" = 0_S';
    f := rationalMap((isomorphismWithP2xP3 V)|X',X);
    f.cache#("directImage",S') = S;
    X'.cache#(S',"toP2xP3") = f;
    bidegree22Fourfold(S',X',V,InputCheck=>o.InputCheck,Verbose=>o.Verbose)
);

bidegree22Fourfold MultiprojectiveVariety := o -> S -> (
    if not(instance(o.InputCheck,ZZ) and o.InputCheck >= -1) then error inputCheckMessage;
    if dim S != 2 then error "expected a surface";
    if shape S === {2,3} then (
        if #basisMem({2,2},S) == 0 then error "the surface is not contained in any hypersurface of bidegree (2,2)";
        return bidegree22Fourfold(S,random({2,2},S),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    );
    Y := ambientVariety S;
    if shape S === {11} and dim Y == 4 then return bidegree22Fourfold(S,Y,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if shape S === {11} and dim Y == 5 then return bidegree22Fourfold(S,Y * random(2,S),Y,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    error "expected a surface in PP^2 x PP^3, or a surface in PP^11 which is a subvariety of a Segre embedding of PP^2 x PP^3 or of a quadric section of it";
);

segreDiagramP2xP3 = (cacheValue "SegreDiagramP2xP3") (P -> (
    if not(shape P === {2,3} and codim P == 0) then error "internal error encountered: expected PP^2 x PP^3";
    s := segreEmbedding P;
    s = rationalMap(s,image s);
    V := target s;
    V.cache#"singularLocus" = 0_V;
    V.cache#"isomorphismWithP2xP3" = inverse s;
    s
));

isomorphismWithP2xP3 = V -> (
    if V.cache#?"isomorphismWithP2xP3" then return V.cache#"isomorphismWithP2xP3";
    V0 := target segreDiagramP2xP3 PP_(coefficientRing V)^{2,3};
    if V.cache#?"isomorphismWithP2xP3" then return V.cache#"isomorphismWithP2xP3";
    f := V ===> V0;
    V.cache#"singularLocus" = 0_V;
    V.cache#"isomorphismWithP2xP3" = (f||V0) * isomorphismWithP2xP3 V0
);

toP2xP3 = method(TypicalValue => RationalMap);
toP2xP3 Bidegree22Fourfold := X -> (
    S := surface X;
    if X.cache#?(S,"toP2xP3") then return X.cache#(S,"toP2xP3");
    f := (isomorphismWithP2xP3 ambientFivefold X)|X;
    X.cache#(S,"toP2xP3") = rationalMap(f,image f)
);

quadricFibrations Bidegree22Fourfold := X -> (
    S := surface X;
    if X.cache#?(S,"quadricFibrations") then return X.cache#(S,"quadricFibrations");
    f := toP2xP3 X;
    F := (ideal target f)_0;
    (u,v) := (matrix {take(gens ring F,3)}, matrix {drop(gens ring F,3)});
    (h1,h2) := toSequence apply(projectionMaps f,p -> quadricFibration(p,Verify=>true));
    A := (1/2) * diff(transpose v,diff(v,F));
    B := (1/2) * diff(transpose u,diff(u,F));
    h1.cache#"discriminantLocusOfQuadricFibration" = projectiveVariety(ideal sub(det A,matrix{gens ring ambient target h1 | {0,0,0,0}}),Saturate=>false);
    h2.cache#"discriminantLocusOfQuadricFibration" = projectiveVariety(ideal sub(det B,matrix{{0,0,0} | gens ring ambient target h2}),Saturate=>false);
    X.cache#(S,"quadricFibrations") = (h1,h2)
);

discriminant Bidegree22Fourfold := o -> X -> (
    S := surface X;
    if X.cache#?(S,"discriminantFourfold") then return last X.cache#(S,"discriminantFourfold");
    pr := try planeRepresentationOfSurfaceInP2xP3 X else null;
    (a,b,c) := if pr === null then multidegreeOfSurfaceInPnxPm (toP2xP3 X) S else (D := pr#1; mlt := pr#5; (D_1^2 - sum(mlt,m -> m_1^2),D_0*D_1 - sum(mlt,m -> m_0*m_1),D_0^2 - sum(mlt,m -> m_0^2)));
    HS2 := degree S;
    if HS2 != a + 2*b + c then error "internal error encountered: the degree of the surface does not agree with its multidegree in PP^2 x PP^3";
    (h1,h2) := quadricFibrations X;
    KSh1 := -2*(euler hilbertPolynomial(S * h1^* random(1,0_(target h1)))) - c;
    KSHS := 2*(sectionalGenus S)-2-HS2;
    chiOS := euler hilbertPolynomial S;
    c2TS := eulerCharacteristic(S,Algorithm=>if o.Algorithm === "Poisson" then null else o.Algorithm);
    KS2 := 12*chiOS-c2TS;
    n := if S.cache#?"FiniteNumberOfNodes" or S.cache#?"singularLocus" or S.cache#?"nonSaturatedSingularLocus" or (S.cache#?"fitVariety" and (S.cache#"fitVariety").cache#?"nonSaturatedSingularLocus") then numberNodes S else 0;
    S2 := c + 6*b + 2*a + 2*KSHS - KSh1 + KS2 - c2TS + 2*n;
    M := X.cache#(S,"LatticeIntersectionMatrix") = matrix{{0,0,2,c},{0,2,2,b},{2,2,0,a},{c,b,a,S2}};
    d := - det M;
    if S.cache#?"FiniteNumberOfNodes" then X.cache#(S,"discriminantFourfold") = (S2,d);
    d
);

compStatusLatticeDisc Bidegree22Fourfold := X -> if X.cache#?(surface X,"LatticeIntersectionMatrix") then 3 else 0;

netTexDescription Bidegree22Fourfold := o -> X -> (
    if o#"UseName" and hasAttribute(X,ReverseDictionary) then return (
        toString getAttribute(X,ReverseDictionary),
        texMath getAttribute(X,ReverseDictionary)
    );
    if o#"Short" then (
        if compStatusLatticeDisc X > 0 then return (
            shortDescriptionFourfold(X,false),
            texMath shortDescriptionFourfoldTeX(X,false)
        ) else return (
            "hypersurface of bidegree (2,2) in PP^2 x PP^3",
            "\\text{hypersurface of bidegree }(2,2)\\text{ in }\\mathbb{P}^{2}\\times\\mathbb{P}^{3}"
        );
    );
    S := surface X;
    (netX,texX) := netTexDescription projectiveVariety ring X;
    netS := surfaceDescription(9,S);
    texS := last netTexDescription(S,"Ambient"=>false,"NumericalInvariants"=>true);
    netStr := net("hypersurface of bidegree (2,2) in PP^2 x PP^3: " | netX);
    netStr = netStr || net "ambient fivefold: Segre embedding of PP^2 x PP^3";
    netStr = netStr || net("surface: " | netS);
    texStr := "\\begin{aligned}&\\text{hypersurface of bidegree }(2,2)\\text{ in }\\mathbb{P}^{2}\\times\\mathbb{P}^{3}\\text{: }" | texX;
    texStr = texStr | newline | "\\\\&\\text{ambient fivefold: Segre embedding of }\\mathbb{P}^{2}\\times\\mathbb{P}^{3}";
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

describe Bidegree22Fourfold := X -> (
    S := surface X;
    d := discriminant X;
    M := X.cache#(S,"LatticeIntersectionMatrix");
    (netS,texS) := netTexDescription(S,"Ambient"=>false,"NumericalInvariants"=>true,"Indent"=>0);
    netDescr := net "Hypersurface of bidegree (2,2) in PP^2 x PP^3";
    netDescr = netDescr || ((net("of discriminant " | (toString d) | " = -det(")) | (net M) | (net ")"));
    netDescr = netDescr || ("containing a " | netS);
    texDescr := "\\begin{aligned}&\\text{Hypersurface of bidegree }(2,2)\\text{ in }\\mathbb{P}^{2}\\times\\mathbb{P}^{3}";
    texDescr = texDescr | newline | "\\\\&\\text{of discriminant }" | (texMath d) | " = -\\det" | (texMath M);
    texDescr = texDescr | newline | "\\\\&\\text{containing a }" | texS;
    if S.cache#?"PlaneRepresentation" then (
        (D0,M0) := S.cache#"PlaneRepresentation";
        netDescr = netDescr || ("whose image in PP^2 x PP^3 has plane representation " | planeRepresentationString(D0,M0));
        texDescr = texDescr | newline | "\\\\&\\text{whose image in }\\mathbb{P}^2\\times\\mathbb{P}^3\\text{ has plane representation }" | planeRepresentationTeX(D0,M0);
    );
    c := M_(0,3);
    secDescr := if c == 0 then "does not meet the generic fiber of the quadric surface fibration over "
                else if c == 1 then "is a rational section of the quadric surface fibration over "
                else "meets the generic fiber of the quadric surface fibration over ";
    secEnd := if c >= 2 then " in " | (toString c) | " points" else "";
    (symb,texSymb) := if c == 1 then ("★ ","\\star\\ ") else ("☆ ","\\mathord{\\☆}\\ ");
    netDescr = netDescr || (symb | "The surface " | secDescr | "PP^2" | secEnd);
    texDescr = texDescr | newline | "\\\\&" | texSymb | "\\text{The surface " | secDescr | "}\\mathbb{P}^{2}\\text{" | secEnd | "}";
    if X.cache#?(S,"parameterCount") then (
        (w,xyz) := X.cache#(S,"parameterCount");
        (x,y,z) := xyz;
        netDescr = netDescr || ("Parameter count: " | (toString w) | " = " | (toString(w+y+(x-1)-z)) | " - (" | (toString y) | " + " | (toString(x-1)) | " - " | (toString z) | ")");
        texDescr = texDescr | newline | "\\\\&\\text{Parameter count: }" | (texMath w) | " = " | (texMath(w+y+(x-1)-z)) | " - (" | (texMath y) | " + " | (texMath(x-1)) | " - " | (texMath z) | ")";
    );
    H := summaryBidegree22 X;
    if H#?"N" then (
        netDescr = netDescr || ("Fano map onto W ⊂ PP^" | (toString H#"N") | (if H#?"W" then " of degree " | (toString (H#"W")_1) | " and sectional genus " | (toString (H#"W")_2) else ""));
        texDescr = texDescr | newline | "\\\\&\\text{Fano map onto }W\\subset\\mathbb{P}^{" | (toString H#"N") | "}" | (if H#?"W" then "\\text{ of degree }" | (texMath (H#"W")_1) | "\\text{ and sectional genus }" | (texMath (H#"W")_2) else "");
    );
    if H#?"U" then (
        netDescr = netDescr || ("Surface U: degree " | (toString (H#"U")_0) | ", sectional genus " | (toString (H#"U")_1) | ", χ(O_U) = " | (toString (H#"U")_2));
        texDescr = texDescr | newline | "\\\\&\\text{Surface }U\\text{: degree }" | (texMath (H#"U")_0) | "\\text{, sectional genus }" | (texMath (H#"U")_1) | "\\text{, }\\chi(\\mathcal{O}_U) = " | (texMath (H#"U")_2);
    );
    if H#?"lines" then (
        (nL,nC) := (H#"lines",H#"others" // 2);
        strC := if nL == 0 and nC == 0 then "No exceptional curves" else "Exceptional curves: " | demark(" and ",select({(nL,"line"),(nC,"conic")},p -> first p > 0) / (p -> (toString first p) | " " | last p | (if first p > 1 then "s" else "")));
        netDescr = netDescr || strC;
        texDescr = texDescr | newline | "\\\\&\\text{" | strC | "}";
    );
    if H#?"lattice" then (
        A := H#"lattice";
        chk := det A + d == 0;
        netDescr = netDescr || ((net "Lattice <D,H> of the double plane: ") | (net A) | net(" (det = " | (toString det A) | ")" | (if chk then " ✓" else "")));
        texDescr = texDescr | newline | "\\\\&\\text{Lattice }\\langle D,H\\rangle\\text{ of the double plane: }" | (texMath A) | "\\text{ (det = }" | (texMath det A) | "\\text{)}" | (if chk then "\\ \\checkmark" else "");
    );
    if X.cache#?"CustomData" then netDescr = netDescr || (toString X.cache#"CustomData");
    netTexMath(netDescr,texDescr | "\\end{aligned}")
);

shortDescriptionFourfold (Bidegree22Fourfold,Boolean) := (X,UseAttribute) -> (
    if UseAttribute and hasAttribute(X,ReverseDictionary) then return toString getAttribute(X,ReverseDictionary);
    "hypersurface of bidegree (2,2) in PP^2 x PP^3 of discriminant " | (toString discriminant X)
);

shortDescriptionFourfoldTeX (Bidegree22Fourfold,Boolean) := (X,UseAttribute) -> (
    if UseAttribute and hasAttribute(X,ReverseDictionary) then return shortTeX texMath getAttribute(X,ReverseDictionary);
    shortTeX("\\text{hypersurface of bidegree }(2,2)\\text{ in }\\mathbb{P}^{2}\\times\\mathbb{P}^{3}\\text{ of discriminant }" | (texMath discriminant X))
);

random Bidegree22Fourfold := o -> X -> (
    S := surface X;
    V := ambientFivefold X;
    X' := bidegree22Fourfold(S,random(2,S) * V,V,InputCheck=>-1);
    if X.cache#?(S,"label") and (not X'.cache#?(S,"label")) then X'.cache#(S,"label") = X.cache#(S,"label");
    X'
);

Bidegree22Fourfold ** Ring := (X,K) -> (
    if not isField K then error "expected a field";
    S := (surface X) ** K;
    if (surface X).cache#?"FiniteNumberOfNodes" and (not S.cache#?"FiniteNumberOfNodes") then S.cache#"FiniteNumberOfNodes" = (surface X).cache#"FiniteNumberOfNodes";
    if (surface X).cache#?"euler" and (not S.cache#?"euler") then S.cache#"euler" = (surface X).cache#"euler";
    bidegree22Fourfold(S,(projectiveVariety ring X) ** K,(ambientFivefold X) ** K,InputCheck=>0)
);

clean Bidegree22Fourfold := X -> (
    K := coefficientRing X;
    x := local x;
    R := K[x_0..x_11];
    S := surface X;
    S' := Var sub(sub(ideal S,vars R),vars ring ambient X);
    X' := Var sub(sub(ideal X,vars R),vars ring ambient X);
    V' := Var sub(sub(ideal ambientFivefold X,vars R),vars ring ambient X);
    if S.cache#?"euler" then S'.cache#"euler" = S.cache#"euler";
    if S.cache#?"FiniteNumberOfNodes" then S'.cache#"FiniteNumberOfNodes" = S.cache#"FiniteNumberOfNodes";
    bidegree22Fourfold(S',X',V',InputCheck=>0)
);

planeRepresentationOfSurfaceInP2xP3 = X -> (
    S := surface X;
    if not (S.cache#?"PlaneRepresentation" and S.cache#?"rationalParametrization") then return;
    (D,M) := S.cache#"PlaneRepresentation";
    V := ambientFivefold X;
    F := matrix parametrize S;
    R := ring F;
    if not (numgens R == 3 and numColumns F == 12) then return;
    pull := map(R,ring ambient V,F);
    (u,v) := toSequence apply(factor isomorphismWithP2xP3 V,f -> (
        w := flatten entries pull lift(matrix f,ring ambient V);
        if all(w,t -> t == 0) then error "internal error encountered: unable to recover the plane representation from the parametrization of the surface";
        apply(w,t -> t // gcd w)
    ));
    if not (#u == 3 and #v == 4) then error "internal error encountered: unexpected isomorphism with PP^2 x PP^3";
    (du,dv) := (first degree first select(u,f -> f != 0),first degree first select(v,f -> f != 0));
    if (du,dv) =!= D then error "the parametrization of the surface does not agree with its plane representation";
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
    if sort mults =!= sort M then error "the base points of the parametrization of the surface do not agree with its plane representation";
    scan(charts,tr -> scan({u,v},w -> (
        m := ord(tr,w);
        if m > 0 and first degree gcd apply(w,f -> part(m,tr f)) > 0 then error "the parametrization of the surface has infinitely near base points";
    )));
    if degree S != (du + dv)^2 - sum(mults,m -> (m_0 + m_1)^2) then error "the parametrization of the surface is not birational, or has unexpected base points";
    (R,D,u,v,pts,mults,charts)
);

dimensionsOfFamilyBidegree22 = X -> (
    L := planeRepresentationOfSurfaceInP2xP3 X;
    if L === null then return;
    (R,D,u,v,pts,mults,charts) := L;
    local m; local loc; local tm; local x; local y; local i;
    K := coefficientRing R;
    h := D_0 + D_1;
    mons := apply({D_0,D_0,D_0,D_1,D_1,D_1,D_1},d -> flatten entries basis(d,R));
    offsets := apply(7,j -> sum(take(mons,j),length));
    nCoeff := sum(mons,length);
    nCols := nCoeff + 2 * #pts;
    jets := flatten flatten flatten for p to #pts-1 list (
        loc = apply(u | v,f -> (charts_p) f);
        tm = apply(mons,l -> apply(l,f -> (charts_p) f));
        i = position(pts_p,t -> t != 0);
        (x,y) = toSequence drop(gens R,{i,i});
        for j to 6 list (
            m = if j < 3 then first mults_p else last mults_p;
            for t to m-1 list for a to t list (
                if coefficient(x^a * y^(t-a),loc_j) != 0 then error "internal error encountered: unexpected base multiplicities";
                toList(offsets_j : 0_K) | apply(tm_j,f -> coefficient(x^a * y^(t-a),f)) | toList(nCoeff - offsets_j - #(mons_j) + 2*p : 0_K)
                | {(a+1) * coefficient(x^(a+1) * y^(t-a),loc_j),(t-a+1) * coefficient(x^a * y^(t-a+1),loc_j)} | toList(2*(#pts-p-1) : 0_K)
            )
        )
    );
    J := if #jets == 0 then map(K^0,K^nCols,0) else matrix(K,jets);
    if rank J != numRows J then error "the base points impose dependent conditions on the plane representation; use the general method with parameterCount(new HodgeSpecialFourfold from X)";
    F := (ideal target toP2xP3 X)_0;
    pullF := map(R,ring F,u | v);
    wts := apply(gens ring F,z -> pullF diff(z,F));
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

parameterCount Bidegree22Fourfold := o -> X -> (
    S := surface X;
    if (not o.Verbose) and X.cache#?(S,"parameterCount") then return X.cache#(S,"parameterCount");
    n := dimensionsOfFamilyBidegree22 X;
    if n === null then return ((lookup(parameterCount,HodgeSpecialFourfold)) o) X;
    (n1,n2,h0) := n;
    Y := ambientFivefold X;
    if o.Verbose then (
        << "-- S: " << net(? S) << endl;
        << "-- X: " << net(? projectiveVariety ring X) << endl;
        << "-- Y: Segre embedding of PP^2 x PP^3 containing X" << endl;
        << "-- S is the image of a surface in PP^2 x PP^3 with plane representation " << planeRepresentationString S.cache#"PlaneRepresentation" << endl;
        << "-- dimension of the family of surfaces in Y with the same plane representation: " << n1 << endl << flush;
    );
    m := #basisMem({2,2},(toP2xP3 X) S);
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

toExternalString Bidegree22Fourfold := X -> (
    t := (lookup(toExternalString,HodgeSpecialFourfold)) X;
    S := surface X;
    if substring(t,#t-5) =!= "X))()" then error "internal error encountered: unable to export the fourfold";
    t = substring(t,0,#t-5);
    summaryBidegree22 X;
    scan({"discriminantFourfold","LatticeIntersectionMatrix","doublePlaneLattice","FanoMapSummary"},k -> if X.cache#?(S,k) then t = t | ///X.cache#(S,"/// | k | ///") = /// | (toExternalString X.cache#(S,k)) | ";" | newline);
    t | "X))()"
);

------------------------------------------------------------------------
------- Fano map, surface U and lattice of the double plane ------------
------------------------------------------------------------------------

formsContainingImageBidegree22 = (f,J,d,RW) -> (
    m := flatten entries basis(d,RW);
    pull := map(ring J,RW,f);
    E := sub(last coefficients matrix{apply(m,g -> (pull g) % J)},coefficientRing RW);
    flatten entries(matrix{m} * sub(gens kernel E,RW))
);

invariantsBidegree22 = (Z,g) -> (
    if g === null then g = groebnerBasis(ideal flatten entries gens ideal Z,Strategy=>"MGB");
    g = matrix{flatten entries g};
    forceGB g;
    J := ideal g;
    Z#"dimVariety" = max(dim J - 1,-1);
    Z#"multidegree" = multidegree J;
    Z.cache#(true,"HilbertPolynomial") = hilbertPolynomial(J,Projective=>true);
    Z
);

imageBidegree22 = (f,J,RW,n) -> (
    d := 2;
    G := formsContainingImageBidegree22(f,J,d,RW);
    Z := invariantsBidegree22(projectiveVariety(ideal G,MinimalGenerators=>false,Saturate=>false),null);
    while dim Z > n do (
        d = d + 1;
        G = G | formsContainingImageBidegree22(f,J,d,RW);
        Z = invariantsBidegree22(projectiveVariety(ideal G,MinimalGenerators=>true,Saturate=>false),null);
    );
    if dim Z != n then error "internal error encountered: unexpected dimension of the image of a rational map";
    Z
);

removeLinearSpacesBidegree22 = (Z,P) -> (
    RW := ring ambient Z;
    K := coefficientRing RW;
    y := gens RW;
    N := #y - 1;
    I := flatten entries gens ideal Z;
    M := matrix{apply(P,p -> gens kernel transpose sub(last coefficients(matrix{select(flatten entries gens ideal p,g -> first degree g == 1)},Monomials=>vars RW),K))};
    sup := apply(I,support);
    occ := apply(y,v -> number(sup,t -> member(v,t)));
    S := take(apply(sort apply(N+1,i -> (occ_i,i)),last),numColumns M + 1);
    lambda := flatten entries((gens kernel transpose M^S)_{0});
    T := select(#S,j -> lambda_j != 0);
    if #T == 0 then error "internal error encountered: unable to find a linear form vanishing on the linear spaces to be removed";
    d := S_(first T);
    l := sum(#S,j -> lambda_j * y_(S_j));
    phi0 := apply(N+1,i -> if i == N then y_d else y_i);
    phi := map(RW,RW,apply(N+1,i -> if i == d then (1/lambda_(first T)) * (y_N - sum(select(#S,j -> S_j != d),j -> lambda_j * phi0_(S_j))) else phi0_i));
    psi := map(RW,RW,apply(N+1,i -> if i == N then l else if i == d then y_N else y_i));
    mins := apply(I,f -> phi f);
    g := groebnerBasis(ideal mins,Strategy=>"MGB");
    G := apply(flatten entries g,f -> f // y_N^(min apply(exponents f,e -> e#N)));
    local cand; local gB; local nf; local A; local sel; local r;
    for e from min apply(G,f -> first degree f) to max apply(G,f -> first degree f) do (
        cand = select(G,f -> first degree f == e);
        if #cand > 0 then (
            gB = forceGB matrix{flatten entries g};
            nf = apply(cand,f -> f % gB);
            A = sub(last coefficients matrix{nf},K);
            sel = {}; r = 0;
            scan(#cand,j -> if rank A_(sel|{j}) > r then (sel = append(sel,j); r = r + 1));
            if #sel > 0 then (
                mins = mins | cand_sel;
                g = groebnerBasis(ideal mins,Strategy=>"MGB");
            );
        );
    );
    invariantsBidegree22(projectiveVariety(psi ideal mins,MinimalGenerators=>false,Saturate=>false),matrix{G})
);

fanoMapDataBidegree22 = (X,verb) -> (
    S := surface X;
    if X.cache#?(S,"FanoMapData") then return X.cache#(S,"FanoMapData");
    f := toP2xP3 X;
    X' := target f;
    K := coefficientRing X;
    R := ring ambient X';
    (x,w) := (take(gens R,3),drop(gens R,3));
    pr := planeRepresentationOfSurfaceInP2xP3 X;
    local s; local toR; local P2; local centres; local b;
    if pr =!= null and (pr#1)_0 == 1 and all(pr#5,m -> first m == 0) then (
        if verb then << "-- map σ : PP^2 --> PP^3 whose graph is the image of the surface in PP^2 x PP^3, and its base points, from the plane representation" << endl << flush;
        (R0,D,u,v,pts,mults,charts) := pr;
        b = D_1;
        s = v;
        toR = map(R,R0,flatten entries(matrix{x} * sub(inverse sub(last coefficients(matrix{u},Monomials=>vars R0),K),R)));
        P2 = PP_K^2;
        centres = apply(select(#pts,i -> last mults_i > 0),i -> (projectiveVariety minors(2,matrix{gens ring P2,apply(u,g -> sub(sub(g,matrix{pts_i}),ring P2))}),last mults_i));
    ) else (
        T := f S;
        (a0,b0,c0) := multidegreeOfSurfaceInPnxPm T;
        if c0 != 1 then error "the Fano map is available only when the surface is a rational section of the quadric surface fibration over PP^2";
        b = b0;
        if verb then << "-- computing the map σ : PP^2 --> PP^3 whose graph is the image of the surface in PP^2 x PP^3, and its base points" << endl << flush;
        (p1,p2) := toSequence projections ambient X';
        p1T := p1|T;
        sigma := (inverse p1T) * (p2|T);
        s = flatten entries matrix sigma;
        toR = map(R,ring first s,x);
        P2 = source sigma;
        centres = apply(decompose baseLocus sigma,z -> (z,(degree(p1T^* z)) // (degree z)));
    );
    if first degree first select(s,g -> g != 0) != b then error "internal error encountered: unexpected degree of the forms defining σ";
    if verb then << "-- computing the syzygies of degree " << b << " of σ, which give the forms of bidegree (" << b << ",1) vanishing on the image of the surface in PP^2 x PP^3" << endl << flush;
    forms := flatten entries(matrix{w} * toR super basis(2*b,kernel matrix{s}));
    mu0 := rationalMap forms;
    RW := ring ambient target mu0;
    if verb then << "-- computing the quadrics containing the image W of the Fano map in PP^" << (#forms - 1) << endl << flush;
    W := projectiveVariety(ideal formsContainingImageBidegree22(forms,ideal 0_R,2,RW),MinimalGenerators=>false,Saturate=>false);
    Syz1 := flatten entries(matrix{w} * toR super basis(2*b-1,kernel matrix{s}));
    if #Syz1 == 0 then error "internal error encountered: σ has no syzygies of degree b-1";
    B := basis({b,1},R);
    E := sub(last coefficients(matrix{forms},Monomials=>B),K);
    F := sub(last coefficients(matrix{flatten apply(Syz1,cw -> apply(x,xi -> xi*cw))},Monomials=>B),K);
    lambda := solve(E,F);
    if E * lambda != F then error "internal error encountered: unable to find the projection from the image of the Fano map to PP^2";
    l := pack(3,flatten entries(vars RW * sub(lambda,RW)));
    X.cache#(S,"FanoMapData") = new HashTable from {"sigmaForms" => apply(s,g -> toR g), "b" => b, "centres" => centres, "map" => mu0, "W" => W, "PP2" => P2, "projectionForms" => l, "baseLocusOfProjection" => projectiveVariety(ideal flatten l,MinimalGenerators=>true,Saturate=>false)}
);

fibreBidegree22 = (dat,U,Z) -> (
    RW := ring ambient U;
    K := coefficientRing RW;
    eqs := flatten apply(flatten entries gens ideal Z,g -> apply(dat#"projectionForms",l -> sub(g,matrix{l})));
    lin := select(eqs,e -> first degree e == 1);
    A := if #lin == 0 then id_(K^(numgens RW)) else gens kernel transpose sub(last coefficients(matrix{lin},Monomials=>vars RW),K);
    t := local t;
    Rt := K[t_0..t_(numColumns A - 1)];
    h := map(Rt,RW,flatten entries(vars Rt * transpose sub(A,Rt)));
    E := h ideal U;
    scan(select(eqs,e -> first degree e > 1),e -> E = E + ideal h e);
    if dim dat#"baseLocusOfProjection" >= 0 then E = saturate(E,h ideal dat#"baseLocusOfProjection");
    (projectiveVariety(E,MinimalGenerators=>true,Saturate=>false),A)
);

embedFromFibreBidegree22 = (C,A,RW) -> (
    r := {};
    scan(numRows A,i -> if #r < numColumns A and rank A^(append(r,i)) > #r then r = append(r,i));
    B := flatten entries(sub(inverse A^r,RW) * transpose (vars RW)_r);
    projectiveVariety(ideal flatten entries(vars RW * sub(gens kernel transpose A,RW)) + (map(RW,ring ideal C,B)) ideal C,MinimalGenerators=>true,Saturate=>false)
);

-- the image W is assigned without the verification of forceImage, which needs a Groebner basis of W (too expensive here)
fanoRationalMap Bidegree22Fourfold := o -> X -> (
    S := surface X;
    if X.cache#?(S,"fanoRationalMap") then return X.cache#(S,"fanoRationalMap");
    dat := fanoMapDataBidegree22(X,o.Verbose);
    mu := rationalMap((isomorphismWithP2xP3 ambientFivefold X) * dat#"map",dat#"W");
    mu#"image" = dat#"W";
    mu#"isDominant" = true;
    if o.Verbose then << "-- Fano map μ : ambient fivefold in PP^11 --> W ⊂ PP^" << dim ambient target mu << ", (x,w) |-> line through σ(x) and w, given by the forms of bidegree (" << dat#"b" << ",1) vanishing on the surface" << endl << flush;
    X.cache#(S,"fanoRationalMap") = mu
);

fanoMap Bidegree22Fourfold := o -> X -> toLegacyRationalMap fanoRationalMap(X,Verbose=>o.Verbose);

surfaceDeterminingInverseOfFanoMap Bidegree22Fourfold := o -> X -> (
    S := surface X;
    if S.cache#?("surfaceDeterminingInverseOfFanoMap",ideal X) then return S.cache#("surfaceDeterminingInverseOfFanoMap",ideal X);
    fanoRationalMap(X,Verbose=>o.Verbose);
    dat := fanoMapDataBidegree22(X,o.Verbose);
    F := (ideal target toP2xP3 X)_0;
    w := drop(gens ring F,3);
    sx := dat#"sigmaForms";
    if o.Verbose then << "-- computing the surface of the points of a general plane of PP^3 on the lines through σ(x) contained in the fibers" << endl << flush;
    Lambda := projectiveVariety(ideal(F,sum(4,j -> sx_j * diff(w_j,F)),sum(w,y -> random(coefficientRing X) * y)),MinimalGenerators=>false,Saturate=>false);
    if dim Lambda != 2 then error "internal error encountered: unexpected dimension of the surface of the points on the lines through the points of the section";
    if o.Verbose then << "-- computing the surface U as the image of this surface" << endl << flush;
    U := imageBidegree22(apply(flatten entries matrix dat#"map",g -> lift(g,ring F)),ideal Lambda,ring ambient target dat#"map",2);
    P := select(apply(dat#"centres",zm -> projectiveVariety(ideal flatten apply(flatten entries gens ideal first zm,g -> apply(dat#"projectionForms",l -> sub(g,matrix{l}))),MinimalGenerators=>true,Saturate=>false)),p -> isSubset(p,U));
    if #P > 0 then (
        if o.Verbose then << "-- removing " << #P << " plane(s) of W over the base points of σ contained in the variety cut out by the quadrics containing U" << endl << flush;
        scan(P,p -> U = removeLinearSpacesBidegree22(U,{p}));
    );
    if dim U != 2 then error "internal error encountered: unexpected dimension of the surface U";
    if o.Verbose then << "-- surface U: " << ? U << endl << flush;
    S.cache#("surfaceDeterminingInverseOfFanoMap",ideal X) = U
);

invariantsOfImageOfFanoMapBidegree22 = X -> (
    W := target fanoRationalMap X;
    if W#"multidegree" === null then invariantsBidegree22(W,null);
    (dim W,degree W,sectionalGenus W)
);

summaryBidegree22 = X -> (
    S := surface X;
    H := new MutableHashTable from (if X.cache#?(S,"FanoMapSummary") then X.cache#(S,"FanoMapSummary") else {});
    if X.cache#?(S,"fanoRationalMap") then (
        mu := X.cache#(S,"fanoRationalMap");
        W := target mu;
        H#"N" = dim ambient W;
        H#"d1" = degreeOfDefiningForms mu;
        H#"gensW" = degrees W;
        if W#"multidegree" =!= null then H#"W" = (dim W,degree W,sectionalGenus W);
    );
    if S.cache#?("surfaceDeterminingInverseOfFanoMap",ideal X) then (
        U := S.cache#("surfaceDeterminingInverseOfFanoMap",ideal X);
        H#"gensU" = degrees U;
        H#"U" = (degree U,sectionalGenus U,euler hilbertPolynomial U);
        if U.cache#?"exceptionalCurves" then (
            H#"lines" = degree first U.cache#"exceptionalCurves";
            H#"others" = degree last U.cache#"exceptionalCurves";
        );
    );
    if X.cache#?(S,"doublePlaneLattice") then H#"lattice" = X.cache#(S,"doublePlaneLattice");
    X.cache#(S,"FanoMapSummary") = new HashTable from H
);

exceptionalCurves Bidegree22Fourfold := o -> X -> (
    U := surfaceDeterminingInverseOfFanoMap(X,Verbose=>o.Verbose);
    if U.cache#?"exceptionalCurves" then return U.cache#"exceptionalCurves";
    dat := fanoMapDataBidegree22(X,o.Verbose);
    centres := dat#"centres";
    if any(centres,zm -> last zm > 3) then error "not implemented yet: the exceptional curves are computed only when the base points of σ have multiplicity at most 3";
    if o.Verbose then << "-- computing the curves of U over the base points of σ (number,multiplicity): " << toString apply(centres,zm -> (degree first zm,last zm)) << endl << flush;
    local E; local A; local m;
    L := {}; C := {};
    for zm in centres do (
        m = last zm;
        (E,A) = fibreBidegree22(dat,U,first zm);
        if m == 2 then (
            if dim E > 0 then error "internal error encountered: unexpected curve on the surface U over a double base point of σ";
        ) else (
            E = select(decompose E,e -> dim e == 1);
            if sum(E,degree) != (if m == 1 then 1 else 2) * degree first zm then error "internal error encountered: unexpected curves on the surface U over a base point of σ";
            E = apply(E,e -> embedFromFibreBidegree22(e,A,ring ambient U));
            if m == 1 then L = L | E else C = C | E;
        );
    );
    L = if #L == 0 then 0_U else sum L;
    C = if #C == 0 then 0_U else sum C;
    if o.Verbose then << "-- exceptional curves: " << (if dim L == 1 then degree L else 0) << " lines and " << (if dim C == 1 then degree C // 2 else 0) << " conics" << endl << flush;
    U.cache#"exceptionalCurves" = (L%U,C%U)
);

-- H^2 = deg(U) + #lines + 4*#conics, since the exceptional lines and conics have self-intersection -1 on the double plane blown up
doublePlaneLattice = method(Options => {Verbose => false});
doublePlaneLattice Bidegree22Fourfold := o -> X -> (
    S := surface X;
    if X.cache#?(S,"doublePlaneLattice") then return X.cache#(S,"doublePlaneLattice");
    U := surfaceDeterminingInverseOfFanoMap(X,Verbose=>o.Verbose);
    (L,C) := exceptionalCurves(X,Verbose=>o.Verbose);
    dat := fanoMapDataBidegree22(X,o.Verbose);
    P2 := dat#"PP2";
    DD := degree first fibreBidegree22(dat,U,point P2);
    DH := degree first fibreBidegree22(dat,U,random(1,0_P2));
    nL := if dim L == 1 then degree L else 0;
    nC := if dim C == 1 then degree C // 2 else 0;
    HH := degree U + nL + 4 * nC;
    Lat := matrix{{DD,DH},{DH,HH}};
    d := discriminant X;
    b := dat#"b";
    if o.Verbose then (
        << "-- U: deg(U) = " << degree U << ", D^2 = " << DD << ", D*H = " << DH << "; exceptional curves: " << nL << " lines and " << nC << " conics" << endl;
        << "-- lattice <D,H> of the double plane: " << toString entries Lat << ", determinant " << det Lat << endl;
        << "-- γ = H - " << (b + 3) << "*D: γ*D = " << (DH - (b + 3) * DD) << ", γ^2 = " << (HH - 2 * (b + 3) * DH + (b + 3)^2 * DD) << endl << flush;
    );
    if - det Lat != d then error("the lattice <D,H> computed on the surface U has determinant " | (toString det Lat) | ", while the discriminant of the fourfold is " | (toString d));
    X.cache#(S,"doublePlaneLattice") = Lat
);

------------------------------------------------------------------------
---------------------------- LaTeX table -------------------------------
------------------------------------------------------------------------

texTableBidegree22 = method(Options => {Verbose => true, KeepFiles => false, FileName => null, OpenPDF => false, "SortRows" => true, "IncludeK3Info" => true, "MaxDimensionW" => 45});
texTableBidegree22 List := o -> L -> (
    if #L == 0 then error "expected a non-empty list";
    if not all(L,X -> instance(X,Bidegree22Fourfold)) then error "expected a list of hypersurfaces of bidegree (2,2) in PP^2 x PP^3";
    if o#"SortRows" then L = sort L;
    local X; local S; local w; local xyz; local A; local d; local H;
    gensTex := l -> concatenate for t in l list "{" | (texMath unsequence toSequence first t) | "}^{" | (texMath last t) | "}\\ ";
    rows := "";
    for i from 1 to #L do (
        X = L_(i-1);
        S = surface X;
        d = discriminant X;
        H = summaryBidegree22 X;
        if o#"IncludeK3Info" and X.cache#?(S,"fanoRationalMap") and not H#?"W" and H#"N" <= o#"MaxDimensionW" then (
            if o.Verbose then << "-- computing degree and sectional genus of W in PP^" << H#"N" << endl << flush;
            invariantsOfImageOfFanoMapBidegree22 X;
            H = summaryBidegree22 X;
        );
        rows = rows | ///\\/// | newline | ///\hline/// | newline | (toString i) | " & ";
        rows = rows | (if X.cache#?"exampleNameInArchive" then tex X.cache#"exampleNameInArchive" else " - ") | " & ";
        rows = rows | (if S.cache#?"PlaneRepresentation" then ///$\mathfrak{S}_{/// | (planeRepresentationTeX S.cache#"PlaneRepresentation") | "}$ " else " - ") | " & ";
        rows = rows | "$" | (toString d) | "$ & ";
        if X.cache#?(S,"parameterCount") then (
            (w,xyz) = X.cache#(S,"parameterCount");
            rows = rows | " $" | (toString w) | " = " | (toString(w + (xyz_0 - 1) + xyz_1 - xyz_2)) | " - (" | (toString xyz_1) | " + " | (toString(xyz_0 - 1)) | " - " | (toString xyz_2) | ")$ & ";
        ) else rows = rows | " - & ";
        if o#"IncludeK3Info" then (
            if H#?"N" then (
                rows = rows | ///$ d_1(\mu) = /// | (toString H#"d1") | " $ & ";
                rows = rows | ///$\begin{array}{c} W\subset\mathbb{P}^{/// | (toString H#"N") | "} ";
                if H#?"W" then rows = rows | (if (H#"W")_0 != 4 then ///\\ \dim(W)=/// | (toString (H#"W")_0) else "") | ///\\ \deg(W)=/// | (toString (H#"W")_1) | ", g(W)=" | (toString (H#"W")_2);
                rows = rows | /// \\ \operatorname{gens\,id.}: /// | (gensTex H#"gensW") | /// \end{array} $ & ///;
            ) else rows = rows | " - & - & ";
            if H#?"U" then (
                rows = rows | /// $\begin{array}{c} \deg(U)=/// | (toString (H#"U")_0) | ///, g(U)=/// | (toString (H#"U")_1) | /// \\ \chi({\mathcal O}_U)= /// | (toString (H#"U")_2) | /// \\ \operatorname{gens\,id.}: /// | (gensTex H#"gensU") | /// \end{array} $ & ///;
            ) else rows = rows | " - & ";
            if H#?"lines" then (
                rows = rows | /// $\begin{array}{ll} \operatorname{num\,lines}: & /// | (toString H#"lines") | /// \\ \deg\operatorname{others}: & /// | (toString H#"others") | /// \end{array}$ & ///;
            ) else rows = rows | " - & ";
            if H#?"lattice" then (
                A = H#"lattice";
                rows = rows | /// $\det /// | (texMath A) | /// = /// | (toString det A) | /// $ /// | (if det A + d == 0 then /// \checkmark /// else "");
            ) else rows = rows | " - ";
            rows = rows | " & ";
        );
        rows = rows | (toString i);
        if o.Verbose then << "-- row " << i << " of " << #L << " done" << endl << flush;
    );
    header := if o#"IncludeK3Info" then ///
\begin{tabular}{|c|c||c|c|c||c|c|c|c||c||c|}
\hline
$i$ & ID & surface $S$ & $d$ & parameter count & $\mu$ & $W$ & $U$ & exc. curves & $\langle D,H\rangle$ & $i$ /// else ///
\begin{tabular}{|c|c||c|c|c||c|}
\hline
$i$ & ID & surface $S$ & $d$ & parameter count & $i$ ///;
    ending := ///
\\ \hline
\end{tabular}

\begin{comment}
\begin{center}
{\footnotesize \today. $S$: plane representation of the image of $S$ in $\mathbb{P}^2\times\mathbb{P}^3$; parameter count: $\mathrm{codim} = 59 - (h^0(N_{S,Y}) + h^0({\mathcal I}_{S,Y}(2)) - 1 - h^0(N_{S,X}))$;
$\langle D,H\rangle$: lattice of the double plane, $D$ pullback of a line, $H$ class of $U$.}
\end{center}
\end{comment}
\end{document}
///;
    tableName := o.FileName;
    if tableName === null then tableName = if o#"IncludeK3Info" then "tableK3" else "tableAll";
    if fileExists(tableName | ".tex") then removeFile(tableName | ".tex");
    if fileExists(tableName | ".pdf") then removeFile(tableName | ".pdf");
    (tableName | ".tex") << latexTablePreamble() << header << rows << ending << close;
    pdflatex := findProgram("pdflatex","pdflatex --version",RaiseError=>false);
    if pdflatex =!= null then (
        runProgram(pdflatex,"-interaction=nonstopmode \"" | tableName | ".tex\" > /dev/null 2>&1",RaiseError=>false,Verbose=>false);
        try removeFile(tableName | ".log");
        try removeFile(tableName | ".aux");
    );
    if not o.KeepFiles and fileExists(tableName | ".pdf") then removeFile(tableName | ".tex");
    if fileExists(tableName | ".pdf") then (
        if o.Verbose then << "-- file " << tableName << ".pdf successfully created in " << currentDirectory() << endl;
        if o.OpenPDF then run("open \"" | tableName | ".pdf\" &");
    ) else (
        if o.Verbose then << "-- file " << tableName << ".tex created in " << currentDirectory() << " (pdflatex not available or failed)" << endl;
    );
    L
);
