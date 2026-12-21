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

hasRationalSection Bidegree22Fourfold := X -> (
    S := surface X;
    if not X.cache#?(S,"LatticeIntersectionMatrix") then discriminant X;
    (X.cache#(S,"LatticeIntersectionMatrix"))_(0,3) == 1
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
    if X.cache#?(S,"AssociatedSurfaceCompleteData") then (
        netDescr = netDescr || "Associated Horikawa surface: double plane in PP(1,1,1,4) branched along the discriminant octic";
        texDescr = texDescr | newline | "\\\\&\\text{Associated Horikawa surface: double plane in }\\mathbb{P}(1,1,1,4)\\text{ branched along the discriminant octic}";
    );
    if X.cache#?(S,"doublePlaneLattice") then (
        A := X.cache#(S,"doublePlaneLattice");
        chk := det A + d == 0;
        netDescr = netDescr || ((net "Lattice <D,A> of the double plane: ") | (net A) | net(" (det = " | (toString det A) | ")" | (if chk then " ✓" else "")));
        texDescr = texDescr | newline | "\\\\&\\text{Lattice }\\langle D,A\\rangle\\text{ of the double plane: }" | (texMath A) | "\\text{ (det = }" | (texMath det A) | "\\text{)}" | (if chk then "\\ \\checkmark" else "");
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
    scan({"discriminantFourfold","LatticeIntersectionMatrix"},k -> if X.cache#?(S,k) then t = t | ///X.cache#(S,"/// | k | ///") = /// | (toExternalString X.cache#(S,k)) | ";" | newline);
    if X.cache#?(S,"DoublePlaneCurves") then (
        z := local z;
        Rz := (coefficientRing X)[z_0..z_3,Degrees=>{1,1,1,4}];
        toRz := C -> "projectiveVariety(sub(" | (toString sub(ideal C,vars Rz)) | ",vars ring PP_K(1,1,1,4)),MinimalGenerators=>false,Saturate=>false)";
        t = t | "z := local z; ringDoublePlane := K[z_0..z_3,Degrees=>{1,1,1,4}];" | newline;
        t = t | ///X.cache#(S,"DoublePlaneCurves") = (/// | (toRz first X.cache#(S,"DoublePlaneCurves")) | "," | (toRz last X.cache#(S,"DoublePlaneCurves")) | ");" | newline;
    );
    t | "X))()"
);

------------------------------------------------------------------------
------------- Double plane and lattice of the double plane -------------
------------------------------------------------------------------------

noFanoMapMessageBidegree22 = "the Fano map is not used for hypersurfaces of bidegree (2,2) in PP^2 x PP^3: the double plane and its lattice are computed directly by associatedHorikawaSurface";

fanoRationalMap Bidegree22Fourfold := o -> X -> error noFanoMapMessageBidegree22;

fanoMap Bidegree22Fourfold := o -> X -> error noFanoMapMessageBidegree22;

surfaceDeterminingInverseOfFanoMap Bidegree22Fourfold := o -> X -> error noFanoMapMessageBidegree22;

exceptionalCurves Bidegree22Fourfold := o -> X -> error noFanoMapMessageBidegree22;

sectionDataBidegree22 = (X,verb) -> (
    S := surface X;
    if X.cache#?(S,"SectionData") then return X.cache#(S,"SectionData");
    f := toP2xP3 X;
    R := ring ambient target f;
    K := coefficientRing X;
    x := take(gens R,3);
    pr := planeRepresentationOfSurfaceInP2xP3 X;
    local s; local b;
    if pr =!= null and (pr#1)_0 == 1 and all(pr#5,m -> first m == 0) then (
        if verb then << "-- map σ : PP^2 --> PP^3 whose graph is the image of the surface in PP^2 x PP^3, from the plane representation" << endl << flush;
        (R0,D,u,v,pts,mults,charts) := pr;
        b = D_1;
        toR := map(R,R0,flatten entries(matrix{x} * sub(inverse sub(last coefficients(matrix{u},Monomials=>vars R0),K),R)));
        s = apply(v,g -> toR g);
    ) else (
        if verb then << "-- computing the map σ : PP^2 --> PP^3 whose graph is the image of the surface in PP^2 x PP^3" << endl << flush;
        T := f S;
        if last multidegreeOfSurfaceInPnxPm T != 1 then error "the double plane and its lattice are available only when the surface is a rational section of the quadric surface fibration over PP^2";
        (p1,p2) := toSequence projections ambient target f;
        p1T := p1|T;
        sigma := (inverse p1T) * (p2|T);
        s = flatten entries matrix sigma;
        s = apply(s,g -> (map(R,ring g,x)) g);
        b = first degree first select(s,g -> g != 0);
    );
    X.cache#(S,"SectionData") = (s,b)
);

doublePlaneDataBidegree22 = (X,verb) -> (
    S := surface X;
    if X.cache#?(S,"DoublePlaneData") then return X.cache#(S,"DoublePlaneData");
    (s,b) := sectionDataBidegree22(X,verb);
    F := (ideal target toP2xP3 X)_0;
    R := ring F;
    K := coefficientRing X;
    w := matrix{drop(gens R,3)};
    A := (1/2) * diff(transpose w,diff(w,F));
    I2 := subsets(4,2);
    sgn := p -> product flatten table(4,4,(i,j) -> if i < j and p_i > p_j then -1 else 1);
    J := matrix table(I2,I2,(I,L) -> if #(set I * set L) > 0 then 0 else sgn(I | L));
    L2 := matrix table(I2,I2,(I,L) -> A_(I_0,L_0) * A_(I_1,L_1) - A_(I_0,L_1) * A_(I_1,L_0));
    Rw := ring PP_K(1,1,1,4);
    toRw := map(Rw,R,take(gens Rw,3) | {0,0,0,0});
    if verb then << "-- double plane Y ⊂ PP(1,1,1,4) branched along the discriminant octic of the quadric surface fibration over PP^2" << endl << flush;
    Y := projectiveVariety(ideal((last gens Rw)^2 - toRw det A),MinimalGenerators=>false,Saturate=>false);
    X.cache#(S,"DoublePlaneData") = new HashTable from {"sigmaForms" => s, "b" => b, "equation" => F, "matrixT" => sub(J,R) * L2, "doublePlane" => Y, "toWeightedRing" => toRw}
);

pluckerCurveBidegree22 = dat -> (
    F := dat#"equation";
    R := ring F;
    K := coefficientRing R;
    x := take(gens R,3);
    w := drop(gens R,3);
    s := dat#"sigmaForms";
    toRw := dat#"toWeightedRing";
    Y := dat#"doublePlane";
    W := last gens ring ambient Y;
    pol := sum(4,j -> s_j * diff(w_j,F));
    (P1,P2) := (apply(4,i -> random K),apply(4,i -> random K));
    a := sub(pol,matrix{x | P1});
    c := sub(pol,matrix{x | P2});
    p := apply(4,i -> c * P1_i - a * P2_i);
    piv := apply(subsets(4,2),I -> s_(I_0) * p_(I_1) - s_(I_1) * p_(I_0));
    Tpi := flatten entries(dat#"matrixT" * transpose matrix{piv});
    E := ideal Y + ideal(toRw sub(F,matrix{x | p})) + ideal apply(6,k -> (toRw piv_k) * W - toRw Tpi_k);
    projectiveVariety(saturate(E,toRw sum(6,k -> (random K) * piv_k)),MinimalGenerators=>true,Saturate=>false)
);

lengthOnDoublePlane = I -> (
    Rw := ring I;
    l := random(1,Rw);
    while dim(I + ideal l) > 0 do l = random(1,Rw);
    t := local t;
    Ra := (coefficientRing Rw)[t_0..t_3];
    h := map(Ra,Rw,gens Ra);
    numColumns basis(Ra/(h I + ideal(h l - 1)))
);

doublePlaneLattice = method(Options => {Verbose => false});
doublePlaneLattice Bidegree22Fourfold := o -> X -> (
    S := surface X;
    if X.cache#?(S,"doublePlaneLattice") and X.cache#?(S,"DoublePlaneCurves") then return X.cache#(S,"doublePlaneLattice");
    dat := doublePlaneDataBidegree22(X,o.Verbose);
    Y := dat#"doublePlane";
    Rw := ring ambient Y;
    local CD; local CA;
    if X.cache#?(S,"DoublePlaneCurves") then (CD,CA) = X.cache#(S,"DoublePlaneCurves") else (
        if o.Verbose then << "-- computing a curve on Y in the Plücker class A: the lines through the point of the section meeting a general line of PP^3" << endl << flush;
        CA = pluckerCurveBidegree22 dat;
        CD = projectiveVariety(ideal Y + ideal random(1,Rw),MinimalGenerators=>true,Saturate=>false);
    );
    DD := lengthOnDoublePlane(ideal CD + ideal random(1,Rw));
    DA := lengthOnDoublePlane(ideal CD + ideal CA);
    Q := Rw/ideal CA;
    n := first degree poincare Q;
    h := hilbertFunction(n,Q);
    if hilbertFunction(n + 1,Q) - h != DA then error "internal error encountered: the Hilbert function of the curve in the Plücker class is not of the expected form";
    pa := 1 + n * DA - h;
    AA := 2 * pa - 2 - DA;
    Lat := matrix{{DD,DA},{DA,AA}};
    d := discriminant X;
    b := dat#"b";
    if o.Verbose then (
        << "-- arithmetic genus of the curve in the class A: " << pa << ", hence A^2 = 2*" << pa << " - 2 - D*A = " << AA << " by adjunction, since K_Y = D" << endl;
        << "-- lattice <D,A> of the double plane: " << toString entries Lat << ", determinant " << det Lat << endl;
        << "-- γ = A - " << (b + 3) << "*D: γ*D = " << (DA - (b + 3) * DD) << ", γ^2 = " << (AA - 2 * (b + 3) * DA + (b + 3)^2 * DD) << endl << flush;
    );
    if - det Lat != d then error("the lattice <D,A> computed on the double plane has determinant " | (toString det Lat) | ", while the discriminant of the fourfold is " | (toString d));
    X.cache#(S,"DoublePlaneCurves") = (CD,CA);
    X.cache#(S,"doublePlaneLattice") = Lat
);

LatticePolarizedHorikawaSurface = new Type of WeightedSurfaceAssociatedToRationalFourfold;

LatticePolarizedHorikawaSurface.synonym = "lattice-polarized Horikawa surface";

associatedHorikawaSurface Bidegree22Fourfold := o -> X -> (
    S := surface X;
    if X.cache#?(S,"AssociatedSurfaceCompleteData") then return X.cache#(S,"AssociatedSurfaceCompleteData");
    printFinalLog := printFinalLogSurface "associated Horikawa ";
    doublePlaneLattice(X,Verbose=>o.Verbose);
    dat := doublePlaneDataBidegree22(X,o.Verbose);
    (CD,CA) := X.cache#(S,"DoublePlaneCurves");
    E := new LatticePolarizedHorikawaSurface from dat#"doublePlane";
    E.cache#"LatticeBasis" = (CD % E,CA % E);
    E.cache#"Hodge-special fourfold" = X;
    X.cache#(S,"AssociatedSurfaceCompleteData") = E;
    if o.Verbose then printFinalLog E;
    E
);

building LatticePolarizedHorikawaSurface := E -> error noFanoMapMessageBidegree22;

basis LatticePolarizedHorikawaSurface := o -> E -> E.cache#"LatticeBasis";

latticeMatrix LatticePolarizedHorikawaSurface := E -> doublePlaneLattice recoverFourfold E;

describe LatticePolarizedHorikawaSurface := E -> (
    (nU,tU) := netTexDescription(E,"UseName"=>false,"Short"=>true);
    M := latticeMatrix E;
    nM := ("Lattice <D,A> of the double plane: " | (net M) | " (det = " | (toString det M) | ")") || "[ use oo(a,b) or map(oo,a,b) for the map defined by |aD+bA|, where (D,A) = basis(oo) ]";
    tM := "\\\\&\\text{Lattice }\\langle D,A\\rangle\\text{ of the double plane: }" | (texMath M) | "\\text{ (det = }" | (texMath det M) | "\\text{)}" | newline | "\\\\&[\\text{use }\\texttt{oo(a,b)}\\text{ or }\\texttt{map(oo,a,b)}\\text{ for the map defined by }|aD+bA|\\text{, where }(D,A)=\\texttt{basis(oo)}]";
    netTexMath(nU || nM,"\\begin{aligned}&" | tU | newline | tM | "\\end{aligned}")
);

residualOfPluckerCurve = E -> (
    if E.cache#?"ResidualOfPluckerCurve" then return E.cache#"ResidualOfPluckerCurve";
    CA := last basis E;
    m := min apply(select(flatten entries gens ideal CA,g -> g % ideal E != 0),g -> first degree g);
    W := (E * random({m},CA)) \ CA;
    E.cache#"ResidualOfPluckerCurve" = (W % E,m)
);

multipleOfCurveOnDoublePlane = (E,C,k) -> (
    if k == 1 then return C;
    projectiveVariety(saturate((ideal C)^k + ideal E),MinimalGenerators=>true,Saturate=>false) % E
);

map (LatticePolarizedHorikawaSurface,ZZ,ZZ) := o -> (E,a,b) -> (
    if E.cache#?("map",a,b) then return E.cache#("map",a,b);
    f := if b == 0 then (
        B := flatten entries lift(basis(a,ring E),ring ambient E);
        (Hom(E,PP_(coefficientRing E)^(#B - 1))) B
    ) else if b < 0 then rationalMap(multipleOfCurveOnDoublePlane(E,last basis E,-b),a) else (
        (W,m) := residualOfPluckerCurve E;
        rationalMap(multipleOfCurveOnDoublePlane(E,W,b),a + b * m)
    );
    if dim target f < 1 then error("the linear system |aD+bA| with (a,b) = " | (toString (a,b)) | " does not define a map");
    E.cache#("map",a,b) = f
);

LatticePolarizedHorikawaSurface Sequence := (E,ab) -> (
    if not(#ab == 2 and instance(first ab,ZZ) and instance(last ab,ZZ)) then error "expected a sequence of two integers";
    if E.cache#?("image",ab) then return E.cache#("image",ab);
    E.cache#("image",ab) = image map(E,first ab,last ab)
);

------------------------------------------------------------------------
---------------------------- LaTeX table -------------------------------
------------------------------------------------------------------------

texTableBidegree22 = method(Options => {Verbose => true, KeepFiles => false, FileName => null, OpenPDF => false, "SortRows" => true, "IncludeK3Info" => true});
texTableBidegree22 List := o -> L -> (
    if #L == 0 then error "expected a non-empty list";
    if not all(L,X -> instance(X,Bidegree22Fourfold)) then error "expected a list of hypersurfaces of bidegree (2,2) in PP^2 x PP^3";
    if o#"IncludeK3Info" then (
        if o.Verbose then << "-- selecting fourfolds containing a rational section of the quadric surface fibration over PP^2..." << endl;
        L = select(L,hasRationalSection);
        if #L == 0 then error "none of the fourfolds in the list contains a rational section of the quadric surface fibration over PP^2";
    );
    if o#"SortRows" then L = sort L;
    local X; local A; local d;
    rows := "";
    for i from 1 to #L do (
        X = L_(i-1);
        d = discriminant X;
        rows = rows | ///\\/// | newline | ///\hline/// | newline | (toString i) | " & ";
        rows = rows | (if X.cache#?"exampleNameInArchive" then tex X.cache#"exampleNameInArchive" else " - ") | " & ";
        rows = rows | (tableRowFourfoldInfoTex X) | " & " | (parameterCountTex X) | " & ";
        if o#"IncludeK3Info" then (
            if o.Verbose and not X.cache#?(surface X,"doublePlaneLattice") then << "-- computing the lattice of the double plane" << endl << flush;
            A = doublePlaneLattice X;
            rows = rows | /// $\det /// | (texMath A) | /// = /// | (toString det A) | /// $ /// | (if det A + d == 0 then /// \checkmark /// else "") | " & ";
        );
        rows = rows | (toString i);
        if o.Verbose then << "-- row " << i << " of " << #L << " done" << endl << flush;
    );
    header := if o#"IncludeK3Info" then ///
\begin{tabular}{|c|c||c|c|l||l|c|c|c||c||c|}
\hline
$i$ & ID & surface $S\subset X$ & & & parameter count & (\textdagger) & (\textdaggerdbl) & (\textsection) & $\langle D,A\rangle$ & $i$ /// else ///
\begin{tabular}{|c|c||c|c|l||l|c|c|c||c|}
\hline
$i$ & ID & surface $S\subset X$ & & & parameter count & (\textdagger) & (\textdaggerdbl) & (\textsection) & $i$ ///;
    ending := ///
\\ \hline
\end{tabular}

\begin{comment}
\begin{center}
{\footnotesize \today. $S$: plane representation of the image of $S$ in $\mathbb{P}^2\times\mathbb{P}^3$; $Y\subset\mathbb{P}^{11}$: Segre embedding of $\mathbb{P}^2\times\mathbb{P}^3$; parameter count: $\mathrm{codim} = 59 - (h^0(N_{S,Y}) + h^0({\mathcal I}_{S,Y}(2)) - 1 - h^0(N_{S,X}))$;
(\textdagger): $h^0(N_{S,Y})$; (\textdaggerdbl): $h^0({\mathcal I}_{S,Y}(2))$; (\textsection): $h^0(N_{S,X})$;
$\langle D,A\rangle$: lattice of the double plane, $D$ pullback of a line, $A$ Pl\"ucker class of the lines through the point of the section.}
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
