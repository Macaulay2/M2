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
    (a,b,c) := multidegreeOfSurfaceInPnxPm (toP2xP3 X) S;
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
