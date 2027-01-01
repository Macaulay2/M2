
------------------------------------------------------------------------
--------------------------- GM fourfolds -------------------------------
------------------------------------------------------------------------

GushelMukaiFourfold = new Type of HodgeSpecialFourfold;

globalAssignment GushelMukaiFourfold;

GushelMukaiFourfold.synonym = "Gushel-Mukai fourfold";

gushelMukaiFourfold = method(TypicalValue => GushelMukaiFourfold, Options => {InputCheck => 1, Verbose => false});

gushelMukaiFourfold (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := o -> (S,X) -> (
    if ring ideal S =!= ring ideal X then error "expected varieties in the same ambient space";
    if not (dim ambient X == 8 and degrees X == {({2},6)} and codim X == 4 and degree X == 10 and sectionalGenus X == 6) then error "expected a 4-dimensional subvariety of PP^8 of degree 10 and sectional genus 6 cut out by 6 quadrics";
    if dim S != 2 then error "expected a surface";
    i := o.InputCheck;
    if not(instance(i,ZZ) and i >= -1) then error inputCheckMessage;
    if i >= 0 then if not isSubset(S,X) then error "the given surface is not contained in the fourfold";
    if i >= 1 then if not isSmooth X then error "expected a smooth GM fourfold";
    if i >= 2 then (
        if not isSmooth S then error "expected a smooth surface";
        if o.Verbose then <<"-- smoothness of the surface verified (assuming equidimensionality)"<<endl;
    );
    if i >= 4 then (
        if S != top S then error "expected an irreducible reduced surface";
        if o.Verbose then <<"-- equidimensionality of the surface verified"<<endl;
    );
    Fourfold := new GushelMukaiFourfold from X;
    if Fourfold#?"SurfaceContainedInTheFourfold" then Fourfold#"SurfaceContainedInTheFourfold" = prepend(S,Fourfold#"SurfaceContainedInTheFourfold") else Fourfold#"SurfaceContainedInTheFourfold" = {S};
    Fourfold
);

gushelMukaiFourfold (Ideal,Ideal) := o -> (idS,idX) -> gushelMukaiFourfold(projectiveVariety idS,projectiveVariety idX,InputCheck=>o.InputCheck,Verbose=>o.Verbose);

gushelMukaiFourfold EmbeddedProjectiveVariety := o -> S -> (
    if dim ambient S == 8 and codim S == 4 and degrees S === {({2},6)} and degree S == 10 then return gushelMukaiFourfold(S * random({2:{1}},0_S),S,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    Y := ambientVariety S;
    er := "expected a surface in a GM fourfold or del Pezzo fivefold or del Pezzo sixfold";
    if dim S != 2 then error er;
    if not((dim ambient Y == 9 and dim Y == 6 and degrees Y === {({2},5)}) or
           (dim ambient Y == 8 and dim Y == 5 and degrees Y === {({2},5)}) or
           (dim ambient Y == 8 and dim Y == 4 and degrees Y === {({2},6)})
          ) then error er;
    if dim Y == 4 then return gushelMukaiFourfold(S,Y,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    local X;
    if dim Y == 5 then (
        X = gushelMukaiFourfold(S,Y * random(2,S),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        X.cache#"AmbientFivefold" = Y;
        return X;
    );
    if dim Y == 6 then (
        if dim linearSpan S > 8 then error "expected linear span of the surface to be of dimension at most 8";
        j := parametrize random(1,linearSpan S);
        T := makeSubvariety(j^^ S,j^^ ambientVariety S);
        if S.cache#?"FiniteNumberOfNodes" and (not T.cache#?"FiniteNumberOfNodes") then T.cache#"FiniteNumberOfNodes" = S.cache#"FiniteNumberOfNodes";
        if S.cache#?"top" and (not T.cache#?"top") then (T.cache#"top" = j^^(S.cache#"top"); if top T == T then T.cache#"top" = T);
        if S.cache#?"singularLocus" and (not T.cache#?"singularLocus") then T.cache#"singularLocus" = j^^(S.cache#"singularLocus");
        if S.cache#?"euler" and (not T.cache#?"euler") then T.cache#"euler" = S.cache#"euler";
        if S.cache#?"linear system on PP^2" and (not T.cache#?"linear system on PP^2") then T.cache#"linear system on PP^2" = S.cache#"linear system on PP^2";
        X = gushelMukaiFourfold(T,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        if instance(Y,GrassmannianVariety) then (
            j = j||Y;
            (source j).cache#"toGrass" = j;
            try assert(ideal ambientFivefold X == ideal source j) else error "internal error encountered";
            X.cache#"AmbientFivefold" = source j;
        );
        return X;
    );
);

gushelMukaiFourfold Ideal := o -> I -> gushelMukaiFourfold(makeSubvariety I,InputCheck=>o.InputCheck,Verbose=>o.Verbose);

gushelMukaiFourfold (String,Ring) := o -> (str,K) -> (
    if match("^GM-[0-9]+$",str) then return exampleGMFourfold(value substring(3,str),K,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    G := GG(K,1,4);
    local X; local S;
    if str === "sigma-plane" then (
        X = gushelMukaiFourfold(schubertCycle({3,1},G),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        X.cache#(surface X,"label") = "GM-V1-4";
        return X;
    );
    if str === "rho-plane" then (
        X = gushelMukaiFourfold(schubertCycle({2,2},G),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        X.cache#(surface X,"label") = "GM-V1-8";
        return X;
    );
    if str === "tau-quadric" then (
        X = gushelMukaiFourfold((schubertCycle({1,1},G) * random({{1},{1}},0_G))%G,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        X.cache#(surface X,"label") = "tau-quadric";
        return X;
    );
    if str === "cubic scroll" then (
        X = gushelMukaiFourfold((schubertCycle({2,0},G) * random({{1},{1}},0_G))%G,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        X.cache#(surface X,"label") = "GM-V1-5";
        return X;
    );
    if str === "quintic del Pezzo surface" then (
        X = gushelMukaiFourfold((G * random({4:{1}},0_G))%G,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        X.cache#(surface X,"label") = "GM-V1-2";
        return X;
    );
    if str === "K3 surface of genus 8 with class (9,5)" then (
        G15 := Grass replace(1,5,Grass ring G);
        pr := legacyRationalMap(G15,ring G,select(gens ambient G15,g -> last last baseName g != 5));
        X = gushelMukaiFourfold(pr sub(ideal for i to 5 list random(1,ambient G15),G15),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        X.cache#(surface X,"label") = "K3 surface of genus 8 with class (9,5)";
        return X;
    );
    if str === "general GM 4-fold of discriminant 20" then (
        (g,T) := first randomS42data(K);
        X = gushelMukaiFourfold((g T)%image(g),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        X.cache#(surface X,"label") = "GM-V1-24";
        return X;
    );
    if #str >= 1 and #str <= 2 then (
        Vstr := value str;
        if instance(Vstr,ZZ) and Vstr >= 1 and Vstr <= 21 then return fourfoldFromTriple(Vstr,GMtables(Vstr,K),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    );
    if str === "nodal surface of degree 11 and genus 3 with class (7,4)" then (
        X = gushelMukaiFourfold([4,5,1,0],[3,5,1,0],"cubic scroll",(1,K),InputCheck=>o.InputCheck,Verbose=>false);
        (surface X).cache#"FiniteNumberOfNodes" = 1;
        X.cache#(surface X,"label") = "mukai26''";
        return X;
    );
    if str === "nodal D44" then (
        X = gushelMukaiFourfold([2,0,0,0],[1,0,0,0],"cubic scroll",K,InputCheck=>o.InputCheck,Verbose=>false);
        (surface X).cache#"FiniteNumberOfNodes" = 1;
        X.cache#(surface X,"label") = "nodal D44";
        return X;
    );
    if str === "triple projection of K3 surface of degree 26" then (
        X = gushelMukaiFourfold([4,5,1],[2,3,0],"cubic scroll",K,InputCheck=>0,Verbose=>false);
        B := projectiveVariety matrix fanoMap X;
        interpolateTop(B,{2},Verbose=>false,cache=>true,"Deep"=>2);
        P := (B\top B)\top B;
        f := rationalMap(P % ambientFivefold X);
        S = (X * f^* f surface X)\(surface X);
        if not(dim S == 2 and degree S == 17 and sectionalGenus S == 11) then error "something went wrong";
        X = gushelMukaiFourfold(S,X,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        X.cache#(surface X,"label") = "gushel26''";
        return X;
    );
    if str === "surface of degree 11 and genus 3 with class (7,4)" then (
        X = gushelMukaiFourfold([4,5,1],[2,3,0],"cubic scroll",K,InputCheck=>0,Verbose=>false);
        S = (X * ((fanoMap X)^* first decompose first exceptionalCurves X))\surface X;
        if not(dim S == 2 and degree S == 11 and sectionalGenus S == 3 and degrees S == {({2},16)}) then error "something went wrong";
        S.cache#"FiniteNumberOfNodes" = 1;
        X = gushelMukaiFourfold(S,X,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        X.cache#(surface X,"label") = "mukai26''";
        return X;
    );
    error(///input string not recognized; permitted strings are:
"GM-1","GM-2",...,"GM-39",
"sigma-plane",
"rho-plane",
"tau-quadric",
"cubic scroll",
"quintic del Pezzo surface",
"K3 surface of genus 8 with class (9,5)",
"general GM 4-fold of discriminant 20",
"1","2",...,"21",
"nodal surface of degree 11 and genus 3 with class (7,4)",
"surface of degree 11 and genus 3 with class (7,4)",
"triple projection of K3 surface of degree 26"///);
);

gushelMukaiFourfold String := o -> str -> gushelMukaiFourfold(str,if PP.ring === null then ZZ/65521 else PP.ring,InputCheck=>o.InputCheck,Verbose=>o.Verbose);

netTexDescription GushelMukaiFourfold := o -> X -> (
    if o#"UseName" and hasAttribute(X,ReverseDictionary) then return (
        toString getAttribute(X,ReverseDictionary),
        texMath getAttribute(X,ReverseDictionary)
    );
    if o#"Short" then (
        if compStatusLatticeDisc X >= 2 then return (
            shortDescriptionFourfold(X,false),
            texMath shortDescriptionFourfoldTeX(X,false)
        ) else return (
            "Gushel-Mukai fourfold",
            "\\text{Gushel-Mukai fourfold}"
        );
    );
    S := surface X;
    F := ambientFivefold X;
    (netX,texX) := netTexDescription projectiveVariety ring X;
    (netF,texF) := netTexDescription F;
    netS := surfaceDescription(9,S);
    texS := last netTexDescription(S,"Ambient"=>false,"NumericalInvariants"=>true);
    netStr := net("GM fourfold: " | netX);
    netStr = netStr || net("ambient fivefold: " | netF);
    netStr = netStr || net("surface: " | netS);
    texStr := "\\begin{aligned}&\\text{GM fourfold: }" | texX;
    texStr = texStr | newline | "\\\\&\\text{ambient fivefold: }" | texF;
    texStr = texStr | newline | "\\\\&\\text{surface: }" | texS;
    if compStatusLatticeDisc X >= 2 then (
        d := discriminant X;
        cS := first cycleClass X;
        M := X.cache#(S,"LatticeIntersectionMatrix");
        (q,r) := quotientRemainder(d,8);
        netStr = netStr || net("class in G(1,4): " | (toString cS));
        netStr = netStr || net "lattice discriminant:";
        netStr = netStr || ((net "det(") | (net M) | net(") = " | (toString d) | " = " | (toString q) | "*8 + " | (toString r)));
        texStr = texStr | newline | "\\\\&\\text{class in }\\mathbb{G}(1,4)\\text{: }" | (replace("s_","\\\\sigma_",texMath cS));
        texStr = texStr | newline | "\\\\&\\text{lattice discriminant:}";
        texStr = texStr | newline | "\\\\&\\det" | (texMath M) | " = " | (texMath d) | " = " | (texMath q) | "\\cdot 8 + " | (texMath r);
    );
    (netStr,texStr | "\\end{aligned}")
);

describe GushelMukaiFourfold := X -> (
    recognize X;
    S := surface X;
    cS := first cycleClass X;
    isGushel := dim singLocus ambientFivefold X >= 0;
    (netS,texS) := netTexDescription(S,"Ambient"=>false,"NumericalInvariants"=>true,"Indent"=>0);
    netDescr := "Special " | shortDescriptionFourfold(X,false);
    netDescr = netDescr || ("containing a " | netS);
    netDescr = netDescr || ("whose class in G(1,4) is " | toString cS);
    (idX,texIdX) := if fourfoldID X =!= null then ("   {ID: " | (toString fourfoldID X) | "}","\\quad\\{ID: " | (toString fourfoldID X) | "\\}") else ("","");
    netDescr = netDescr || ((if isGushel then "Type: Gushel (not ordinary)" else "Type: ordinary") | idX);
    texDescr := "\\begin{aligned}&\\text{Special }" | (texMath shortDescriptionFourfoldTeX(X,false));
    texDescr = texDescr | newline | "\\\\&\\text{containing a }" | texS;
    texDescr = texDescr | newline | "\\\\&\\text{whose class in }\\mathbb{G}(1,4)\\text{ is }" | replace("s_","\\\\sigma_",texMath cS);
    texDescr = texDescr | newline | "\\\\&\\text{" | (if isGushel then "Type: Gushel (not ordinary)" else "Type: ordinary") | texIdX | "}";
    if recognize X === "gushel26''" then (
        if isGushel then (
            netDescr = netDescr || "(case considered in Section 1 of arXiv:2003.07809)";
            texDescr = texDescr | newline | "\\\\&\\text{(case considered in Section 1 of arXiv:2003.07809)}";
        ) else (
            netDescr = netDescr || "(case discovered in November 2021; see also Section 1 of arXiv:2003.07809)";
            texDescr = texDescr | newline | "\\\\&\\text{(case discovered in November 2021; see also Section 1 of arXiv:2003.07809)}";
        );
    );
    if recognize X === "mukai26''" and isGushel then (
        netDescr = netDescr || "(case considered in Section 2 of arXiv:2003.07809)";
        texDescr = texDescr | newline | "\\\\&\\text{(case considered in Section 2 of arXiv:2003.07809)}";
    );
    if recognize X === "mukai26''" and not isGushel then (
        netDescr = netDescr || "(case considered in Section 3 of arXiv:2003.07809)";
        texDescr = texDescr | newline | "\\\\&\\text{(case considered in Section 3 of arXiv:2003.07809)}";
    );
    if computationStatus X >= 0 then (
        (netMirror,texMirror) := describeMirrorFourfoldAndK3 X;
        netDescr = netDescr || (computationStatusLog X) || netMirror;
        texDescr = texDescr | newline | "\\\\&\\text{" | computationStatusLog X | "}";
        texDescr = texDescr | newline | "\\\\" | texMirror;
    );
    if X.cache#?(S,"parameterCount") then (
        (w,xyz) := X.cache#(S,"parameterCount");
        (x,y,z) := xyz;
        if w =!= 39 - (y+(x-1)-z) then error "internal error encountered";
        netDescr = netDescr || ("Parameter count: " | toString w | " = 39 - (" | toString y | " + " | toString(x-1) | " - " | toString z | ")");
        texDescr = texDescr | newline | "\\\\&\\text{Parameter count: }" | (texMath w) | " = 39 - (" | (texMath y) | " + " | (texMath(x-1)) | " - " | (texMath z) | ")";
    );
    if X.cache#?(S,"periodParameterCount") then (
        (wP,mr) := X.cache#(S,"periodParameterCount");
        r := last mr;
        if wP =!= 55 - r then error "internal error encountered";
        netDescr = netDescr || ("Parameter count in the period domain: " | (toString wP) | " = 20 - (" | (toString r) | " - 35)");
        texDescr = texDescr | newline | "\\\\&\\text{Parameter count in the period domain: }" | (texMath wP) | " = 20 - (" | (texMath r) | " - 35)";
    );
    if X.cache#?"CustomData" then netDescr = netDescr || (toString X.cache#"CustomData");
    netTexMath(netDescr,texDescr | "\\end{aligned}")
);

shortDescriptionFourfold (GushelMukaiFourfold,Boolean) := (X,UseAttribute) -> (
    if UseAttribute and hasAttribute(X,ReverseDictionary) then return toString getAttribute(X,ReverseDictionary);
    d := discriminant X;
    discrStr := toString d;
    if d % 8 == 2 then (
        (a,b) := last cycleClass X;
        if even(a+b) and odd(b) then (
            discrStr = discrStr | "(')";
        ) else if odd(a+b) and even(b) then (
            discrStr = discrStr | "('')";
        ) else error "internal error encountered";
    );
    "Gushel-Mukai fourfold of discriminant " | discrStr
);

shortDescriptionFourfoldTeX (GushelMukaiFourfold,Boolean) := (X,UseAttribute) -> (
    if UseAttribute and hasAttribute(X,ReverseDictionary) then return shortTeX texMath getAttribute(X,ReverseDictionary);
    d := discriminant X;
    discrStr := "{" | (texMath d) | "}";
    if d % 8 == 2 then (
        (a,b) := last cycleClass X;
        if even(a+b) and odd(b) then (
            discrStr = discrStr | "^{'}";
        ) else if odd(a+b) and even(b) then (
            discrStr = discrStr | "^{''}";
        ) else error "internal error encountered";
    );
    shortTeX("\\text{Gushel-Mukai fourfold in }\\mathcal{GM}_" | discrStr)
);

discriminant GushelMukaiFourfold := o -> X -> (
    if X.cache#?(surface X,"discriminantFourfold") then return last X.cache#(surface X,"discriminantFourfold");
    S := surface X;
    degS := degree S; g := sectionalGenus S; chiOS := euler hilbertPolynomial S;
    chiS := eulerCharacteristic(S,Algorithm=>if o.Algorithm === "Poisson" then null else o.Algorithm);
    KS2 := 12*chiOS-chiS;
    KSHS := 2*g-2-degS;
    (a,b) := last cycleClass X;
    n := if S.cache#?"FiniteNumberOfNodes" or S.cache#?"singularLocus" or S.cache#?"nonSaturatedSingularLocus" or (S.cache#?"fitVariety" and (S.cache#"fitVariety").cache#?"nonSaturatedSingularLocus") then numberNodes S else 0;
    S2 := 3*a + 4*b + 2*KSHS + 2*KS2 - 12*chiOS + 2*n;
    X.cache#(S,"LatticeIntersectionMatrix") = matrix {{2,0,b},{0,2,a-b},{b,a-b,S2}};
    d := 4*S2 - 2*(b^2+(a-b)^2);
    if S.cache#?"FiniteNumberOfNodes" then X.cache#(surface X,"discriminantFourfold") = (S2,d);
    d
);

cycleClass GushelMukaiFourfold := X -> (
    if X.cache#?(surface X,"classSurfaceInG14") then return X.cache#(surface X,"classSurfaceInG14");
    S := surface X;
    j := toGrass X;
    cS := cycleClass makeSubvariety(j S,target j);
    ab := toSequence flatten entries lift(transpose last coefficients(cS,Monomials=>vars ring cS),ZZ);
    X.cache#(surface X,"classSurfaceInG14") = (cS,ab)
);

map GushelMukaiFourfold := o -> X -> associatedMapFromFivefold X;

recognizeGMFourfold = X -> (
    S := surface X;
    d := discriminant X;
    e := eulerCharacteristic S;
    (a,b) := last cycleClass X;
    invS := (degree S,sectionalGenus S,euler hilbertPolynomial S);
    degs := flatten degrees ideal S;
    if (d == 10 and e == 11 and a == 5 and b == 3 and invS == (8,3,1) and degs == {1, 1, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-1";
    if (d == 10 and e == 7 and a == 3 and b == 2 and invS == (5,1,1) and degs == {1, 1, 1, 2, 2, 2, 2, 2}) then return "GM-V1-2";
    if (d == 10 and e == 11 and a == 5 and b == 4 and invS == (9,3,1) and degs == {1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-3";
    if (d == 10 and e == 3 and a == 1 and b == 0 and invS == (1,0,1) and degs == {1, 1, 1, 1, 1, 1}) then return "GM-V1-4";
    if (d == 12 and e == 4 and a == 2 and b == 1 and invS == (3,0,1) and degs == {1, 1, 1, 1, 2, 2, 2}) then return "GM-V1-5";
    if (d == 12 and e == 9 and a == 4 and b == 3 and invS == (7,2,1) and degs == {1, 1, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-6";
    if (d == 12 and e == 10 and a == 6 and b == 3 and invS == (9,3,1) and degs == {1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-7";
    if (d == 12 and e == 3 and a == 0 and b == 1 and invS == (1,0,1) and degs == {1, 1, 1, 1, 1, 1}) then return "GM-V1-8";
    if (d == 12 and e == 4 and a == 2 and b == 3 and invS == (5,0,1) and degs == {1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-9";
    if (d == 16 and e == 10 and a == 6 and b == 4 and invS == (10,3,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-10";
    if (d == 16 and e == 12 and a == 6 and b == 4 and invS == (10,4,1) and degs == {1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-11";
    if (d == 16 and e == 6 and a == 4 and b == 2 and invS == (6,1,1) and degs == {1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-12";
    if (d == 16 and e == 8 and a == 4 and b == 4 and invS == (8,2,1) and degs == {1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-13";
    if (d == 18 and e == 8 and a == 5 and b == 3 and invS == (8,2,1) and degs == {1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-14";
    if (d == 18 and e == 9 and a == 5 and b == 5 and invS == (10,3,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-15";
    if (d == 18 and e == 13 and a == 7 and b == 5 and invS == (12,5,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-16";
    if (d == 18 and e == 3 and a == 3 and b == 1 and invS == (4,0,1) and degs == {1, 1, 1, 2, 2, 2, 2, 2, 2}) then return "GM-V1-17";
    if (d == 18 and e == 6 and a == 3 and b == 3 and invS == (6,1,1) and degs == {1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-18";
    if (d == 18 and e == 10 and a == 5 and b == 4 and invS == (9,3,1) and degs == {1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-19";
    if (d == 18 and e == 11 and a == 7 and b == 4 and invS == (11,4,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-20";
    if (d == 18 and e == 4 and a == 3 and b == 2 and invS == (5,0,1) and degs == {1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-21";
    if (d == 18 and e == 5 and a == 5 and b == 2 and invS == (7,1,1) and degs == {1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-22";
    if (d == 18 and e == 5 and a == 3 and b == 4 and invS == (7,1,1) and degs == {1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-23";
    if (d == 20 and e == 7 and a == 6 and b == 3 and invS == (9,2,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-24";
    if (d == 20 and e == 11 and a == 6 and b == 5 and invS == (11,4,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-25";
    if (d == 20 and e == 4 and a == 4 and b == 3 and invS == (7,0,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-26";
    if (d == 24 and e == 9 and a == 6 and b == 4 and invS == (10,3,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-27";
    if (d == 24 and e == 11 and a == 6 and b == 4 and invS == (10,4,1) and degs == {1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-28";
    if (d == 24 and e == 3 and a == 2 and b == 2 and invS == (4,0,1) and degs == {1, 1, 1, 2, 2, 2, 2, 2, 2}) then return "GM-V1-29";
    if (d == 26 and e == 12 and a == 7 and b == 5 and invS == (12,5,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-30";
    if (d == 26 and e == 7 and a == 5 and b == 4 and invS == (9,2,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-31";
    if (d == 28 and e == 10 and a == 6 and b == 5 and invS == (11,4,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-32";
    if (d == 28 and e == 5 and a == 4 and b == 3 and invS == (7,1,1) and degs == {1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-33";
    if (d == 34 and e == 4 and a == 5 and b == 3 and invS == (8,1,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-34";
    if (d == 18 and e == 12 and a == 9 and b == 4 and invS == (13,6,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 3}) then return "GM-V1-35";
    if (d == 24 and e == 11 and a == 8 and b == 4 and invS == (12,5,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-36";
    if (d == 26 and e == 14 and a == 9 and b == 5 and invS == (14,7,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-37";
    if (d == 34 and e == 13 and a == 9 and b == 5 and invS == (14,7,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "GM-V1-38";
    if (d == 36 and e == 12 and a == 8 and b == 5 and invS == (13,6,1) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 3}) then return "GM-V1-39";
    --
    if (d == 10 and e == 4 and a == 1 and b == 1 and invS == (2,0,1) and degs == {1, 1, 1, 1, 1, 2}) then return "tau-quadric";
    if (d == 10 and e == 4 and a == 3 and b == 1 and invS == (4,0,1) and degs == {1, 1, 1, 2, 2, 2, 2, 2, 2}) then return "quartic scroll with class (3,1)";
    if (d == 10 and e == 24 and a == 9 and b == 5 and invS == (14,8,2) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "K3 surface of genus 8 with class (9,5)";
    if (d == 16 and e == 24 and a == 8 and b == 6 and invS == (14,8,2) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "K3 surface of genus 8 with class (8,6)";
    if (d == 18 and e == 13 and a == 7 and b == 4 and invS == (11,5,1) and degs == {1, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "surface of degree 11 and genus 5 with class (7,4)";
    --
    if (d == 26 and e == 25 and a == 11 and b == 6 and invS == (17,11,2) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then return "gushel26''";
    if ((d == 18 or d == 26) and e == 3 and a == 7 and b == 4 and invS == (11,3,0) and degs == {2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2}) then if numberNodes(S,Verbose=>false) == 1 and discriminant X == 26 then return "mukai26''";
    --
    "NotRecognized"
);

random GushelMukaiFourfold := o -> X -> (
    X' := gushelMukaiFourfold(surface X,random(2,surface X) * ambientFivefold X,InputCheck=>-1);
    X'.cache#"AmbientFivefold" = ambientFivefold X;
    if X.cache#?(surface X,"label") and (not X'.cache#?(surface X',"label")) then X'.cache#(surface X',"label") = X.cache#(surface X,"label");
    X'
);

toGrass = method(TypicalValue => RationalMap);

toGrass EmbeddedProjectiveVariety := (cacheValue "toGrass") (X -> (
    K := coefficientRing X;
    Y6 := GG(K,1,4);
    if dim X == 6 and dim ambient X == 9 and degrees X == {({2},5)} and degree X == 5
    then return (findIsomorphism(X,Y6,Verify=>true))||Y6;
    if dim X == 5 and dim ambient X == 8 and degrees X == {({2},5)} and degree X == 5
    then (
        if dim singLocus X == -1 then return ((findIsomorphism(X,Y5 K,Verify=>true))||(Y5 K)) * (mapY5 K);
        p := sum decompose singLocus X;
        if not isPoint p then error "expected a point to be the vertex of a cone";
        p' := Var ideal submatrix'(vars ring ambient X,{0});
        f := inverse findIsomorphism(p,p',Verify=>true);
        X' := f^^ X;
        j := toGrass Var sub(ideal X',K[flatten entries submatrix'(vars ring ambient X,{0})]);
        y0 := local y0;
        coneG := quotient sub(ideal target j,K[y0,gens ring ambient target j]);
        J := rationalMap(
                 legacyRationalMap(ring X,ring X',matrix first factor inverse f) *
                 legacyRationalMap(ring X',coneG,matrix{{first gens ring ambient X}}|sub(lift(matrix first factor j,ring ambient source j),ring ambient X))
             );
        if not(source J == X and degree(J,Strategy=>"random point") == 1) then error "internal error encountered";
        return J;
    );
    if dim X == 4 and dim ambient X == 7 and degrees X == {({2},5)} and degree X == 5
    then return ((findIsomorphism(X,Y4 K,Verify=>true))||(Y4 K)) * (mapY4 K);
    if dim X == 4 and dim ambient X == 8 and degrees X == {({2},6)} and degree X == 10
    then (
        Y := varietyDefinedBylinearSyzygies X;
        psi := toGrass Y;
        if dim singLocus Y == -1 then return psi|X;
        return psi * legacyRationalMap(ring target psi,ring Y6,submatrix'(vars ring ambient target psi,{0}));
    );
    error "expected a Gushel-Mukai fourfold, or a del Pezzo fourfold/fivefold/sixfold";
));

toGrass GushelMukaiFourfold := (cacheValue "toGrass") (X -> ( -- for better documentation
    Y := ambientFivefold X;
    psi := toGrass Y;
    if dim singLocus Y == -1 then return psi|X;
    K := coefficientRing X;
    check rationalMap((psi|X) * legacyRationalMap(ring target psi,ring GG(K,1,4),submatrix'(vars ring ambient target psi,{0})),GG(K,1,4))
));

isAdmissibleGM = method();

isAdmissibleGM ZZ := d -> (
    if d <= 8 then return false;
    if d % 8 == 0 then return false;
    if d % 8 != 2 and d % 8 != 4 then return false;
    for p from 3 to floor(d/2) do if ((p % 4 == 0 or p % 4 == 2 or p % 4 == 3) and isPrime p and d % p == 0) then return false;
    return true;
);

isAdmissibleGM GushelMukaiFourfold := X -> isAdmissibleGM discriminant X;

parameterCount GushelMukaiFourfold := o -> X -> (
    S := surface X;
    if (not o.Verbose) and X.cache#?(S,"parameterCount") then return X.cache#(S,"parameterCount");
    Y := ambientFivefold X;
    if o.Verbose then << "-- S: " << net(? S) << endl;
    if o.Verbose then << "-- X: GM fourfold containing S" << endl;
    if o.Verbose then << "-- Y: del Pezzo fivefold containing X" << endl;
    N := normalSheaf(S,Y);
    h1N := rankHH(1,N);
    if o.Verbose then << "-- h^1(N_{S,Y}) = " << h1N << endl;
    if h1N != 0 then error "condition not satisfied: h^1(N_{S,Y}) = 0";
    h0N := rankHH(0,N);
    if o.Verbose then << "-- h^0(N_{S,Y}) = " << h0N << endl << flush;
    m := (# basisMem({2},S)) - 5;
    OS := OO_(variety S);
    h1OS2 := rank HH^1 (OS(2));
    if h1OS2 != 0 then error "condition not satisfied: h^1(O_S(2)) = 0";
    m' := 40 - ((hilbertPolynomial S) 2);
    if m != m' then error "condition not satisfied: h^0(I_{S,Y}(2)) == h^0(O_Y(2)) - χ(O_S(2))";
    if o.Verbose then (
        << "-- h^1(O_S(2)) = 0, ";
        << "and h^0(I_{S,Y}(2)) = " << m << " = h^0(O_Y(2)) - χ(O_S(2));" << endl;
        << "-- in particular, h^0(I_{S,Y}(2)) is minimal" << endl;
    );
    if o.Verbose then << "-- h^0(N_{S,Y}) + " << (m-1) << " = " << (h0N + m - 1) << endl;
    NX := normalSheaf(S,X);
    h0NX := rankHH(0,NX);
    if o.Verbose then << "-- h^0(N_{S,X}) = " << h0NX << endl;
    if o.Verbose then << "-- dim{[X] : S ⊂ X ⊂ Y} >= " << (h0N + m - 1 - h0NX) << endl;
    if o.Verbose then << "-- dim P(H^0(O_Y(2))) = 39" << endl;
    w := 39 - (h0N + m - 1 - h0NX);
    if o.Verbose then << "-- codim{[X] : S ⊂ X ⊂ Y} <= " << w << endl;
    if X.cache#?(S,"parameterCount") and X.cache#(S,"parameterCount") =!= (w,(m,h0N,h0NX)) then error "internal error encountered in parameterCount: cached and computed values differ";
    X.cache#(S,"parameterCount") = (w,(m,h0N,h0NX))
);

unirationalParametrization GushelMukaiFourfold := X -> (
    if X.cache#?(surface X,"unirationalParametrization") then return X.cache#(surface X,"unirationalParametrization");
    (Q,om,J,perm) := dualInputData X;
    K := ring Q;
    T := dualWedge dualFrame gens ker dualSkew om;
    M := transpose T * Q * T;
    if rank M^{0..3}_{0..3} < 3 then error "expected a Gushel-Mukai fourfold whose sigma-quadric has rank at least 3";
    y := local y;
    R3 := K[y_0..y_3];
    s := parametrize projectiveVariety ideal((vars R3) * sub(M^{0..3}_{0..3},R3) * transpose vars R3);
    z := local z;
    P4 := projectiveVariety(K[z_0..z_4]);
    R4 := ring P4;
    u := (map(R4,ring ambient source s,{R4_0,R4_1,R4_2})) transpose lift(matrix s,ring ambient source s);
    p := u || map(R4^6,R4^1,0);
    v0 := map(R4^1,R4^1,0) || u;
    a := ((R4_0)^3 || map(R4^4,R4^1,0)) + R4_3 * v0;
    l := transpose v0 * sub(dualSkew(transpose T * om),R4);
    W := sub(random(K^5,K^4),R4);
    u3 := R4_0 * ((l * W_{1})_(0,0) * W_{0} - (l * W_{0})_(0,0) * W_{1}) + R4_4 * ((l * W_{3})_(0,0) * W_{2} - (l * W_{2})_(0,0) * W_{3});
    q := matrix apply(dualLexPairs,ij -> {a_(ij_0,0) * u3_(ij_1,0) - a_(ij_1,0) * u3_(ij_0,0)});
    MR := sub(M,R4);
    x := sub(dualLeftInverse(J) * T,R4) * ((transpose q * MR * q)_(0,0) * p - 2 * (transpose p * MR * q)_(0,0) * q);
    g := gcd flatten entries x;
    Psi := (Hom(P4,X)) {matrix{apply(flatten entries x,e -> e // g)}};
    if not isSubset(Psi point P4,X) then error "internal error encountered: wrong unirational parametrization";
    X.cache#(surface X,"unirationalParametrization") = Psi
);

gushelFourfold = method(TypicalValue => GushelMukaiFourfold);
gushelFourfold GushelMukaiFourfold := X -> (
    Y := ambientFivefold X;
    if dim singLocus Y >= 0 then return X;
    S := surface X;
    if dim linearSpan S > 7 then error "expected linear span of the surface to be of dimension at most 7";
    j := parametrize random(1,linearSpan S);
    M := j^^ Y;
    if not isSmooth M then error "the 4-dimensional linear sections of GG(1,4) containing the surface are singular";
    discriminant X;
    f := cone M;
    T := makeSubvariety((f^* (j^^ S)) * random(1,0_(source f)),source f);
    scan({"FiniteNumberOfNodes","euler","linear system on PP^2"},k -> if S.cache#?k then T.cache#k = S.cache#k);
    X' := gushelMukaiFourfold T;
    scan({"label","classSurfaceInG14","LatticeIntersectionMatrix","discriminantFourfold"},k -> if X.cache#?(S,k) then X'.cache#(T,k) = X.cache#(S,k));
    X'
);

------------------------------------------------------------------------
---------------- arXiv:2002.07026 --------------------------------------
------------------------------------------------------------------------

labelsOfCasesOfTable1 = {"tau-quadric", "quartic scroll with class (3,1)", "K3 surface of genus 8 with class (9,5)", "GM-V1-2", "GM-V1-3", "GM-V1-4", "GM-V1-5", "GM-V1-6", "GM-V1-8", "GM-V1-11", "GM-V1-10", "K3 surface of genus 8 with class (8,6)", "GM-V1-16", "GM-V1-14", "GM-V1-19", "surface of degree 11 and genus 5 with class (7,4)", "GM-V1-24", "GM-V1-26", "GM-V1-27", "GM-V1-29", "GM-V1-30"};

GMtables = method(Options => {Verify => true});
GMtables (ZZ,Ring) := o -> (i,K) -> (
    if i < 1 or i > 21 then error "expected an integer between 1 and 21";
    t := gens ring PP_K^2;
    s := rationalMap legacyRationalMap(ring PP_K^2,ring PP_K^5,{t_0^2,t_0*t_1,t_1^2,t_0*t_2,t_1*t_2,0});
    S := image s;
    p0 := Var ideal(t_0,t_1); -- base point of s
    assert(p0 == baseLocus s);
    x := gens ring PP_K^5;
    L0 := Var ideal(x_0,x_1,x_2,x_5); -- directrix line of S
    u := gens ring PP_K^3;
    b := rationalMap legacyRationalMap(ring PP_K^3,ring PP_K^5,{u_0^3*u_1-u_0*u_1^3, u_0^2*u_1^2-u_0*u_1^3+u_0^3*u_2-u_1^3*u_3, u_0^2*u_1*u_2-u_1^3*u_3, -u_0^2*u_1^2+u_0*u_1^3+u_0*u_1^2*u_2-u_1^3*u_3, u_0^2*u_1*u_3-u_1^3*u_3, u_0^2*u_1^2-u_0*u_1^3+u_0*u_1^2*u_3-u_1^3*u_3});
    B := image b;
    E := (Var ideal(u_0,u_1), Var ideal(u_3,u_0), Var ideal(u_2,u_1), Var ideal(u_2-u_3,u_0-u_1)); -- base locus of b: E_0 triple line, E_1,E_2,E_3 simple lines
    assert(⋃ {3*E_0,E_1,E_2,E_3} == baseLocus b);
    pE := apply(E,L -> parametrize L);
    curveOnS := e -> (
        assert(instance(e,ZZ) and e >= 1 and e <= 4);
        local j;
        if e == 1 then j = parametrize random({1},p0);
        if e == 2 then j = parametrize random({1},0_(PP_K^2));
        if e == 3 then j = inverse rationalMap(p0_(random({2},p0)));
        if e == 4 then (
            p1 := point PP_K^2;
            j = inverse rationalMap(p1_(random({2},p1)));
        );
        g := rationalMap(j * s,Dominant=>true);
        (target g).cache#"rationalParametrization" = g;
        return target g;
    );
    curveOnB := e  -> (
        assert(instance(e,ZZ) and e >= 1 and e <= 5);
        local C; local p; local p'; local p''; local j;
        if e == 1 then (
            p = point source pE_0;
            C = random({{1},{1}},pE_0 p);
            j = parametrize C;
        );
        if e == 2 then (
            p = point source pE_0;
            p' = point source pE_0;
            C = random({{2},{1}},pE_0(p) + pE_0(p'));
            j = inverse rationalMap((pE_0 p)_C);
        );
        if e == 3 then (
            p = point source pE_0;
            p' = point source pE_1;
            p'' = point source pE_2;
            C = random({{2},{1}},pE_0(p) + pE_1(p') + pE_2(p''));
            j = inverse rationalMap((pE_0 p)_C);
        );
        if e == 4 then (
            p = point source pE_0;
            p' = point source pE_1;
            C = random({{2},{1}},pE_0(p) + pE_1(p'));
            j = inverse rationalMap((pE_0 p)_C);
        );
        if e == 5 then (
            p = point source pE_0;
            C = random({{2},{1}},pE_0 p);
            j = inverse rationalMap((pE_0 p)_C);
        );
        g := rationalMap(j * b,Dominant=>true);
        (target g).cache#"rationalParametrization" = g;
        return target g;
    );
    SB :=     {,S,S,S,S,B,S,S,B,S,B,B,S,S,S,S,S,S,B,B,S,S};
    degsV :=  {,2,2,8,4,3,1,3,2,1,4,4,8,7,4,6,6,5,4,4,4,7};
    sGenV :=  {,0,0,5,1,0,0,0,0,0,1,0,5,3,1,2,3,1,0,0,0,3};
    degsC :=  {,2,1,4,3,2,1,3,1,1,4,4,4,4,2,4,3,3,5,4,4,4};
    inters := {,0,0,0,0,7,0,0,5,0,4,6,0,0,0,0,0,0,3,6,0,0};
    verify := (i0,S',V',C') -> (
        if not o.Verify then return (S',V',C');
        try assert(
            S' == SB_i0 and
            dim V' == 2 and
            degree V' == degsV_i0 and
            sectionalGenus V' == sGenV_i0 and
            dim C' == 1 and
            degree C' == degsC_i0 and
            sectionalGenus C' == 0 and
            isSubset(C',S') and isSubset(C',V') and
            degree((S' * V') \ C') == inters_i0
        ) else error ("something went wrong while constructing a triple for case "|toString(i));
        return (S',V',C');
    );
    local C; local p; local j; local D; local V; local v; local phi;
    if i == 1 then (
        C = curveOnS 2;
        V = random({{1},{1},{2}},C);
        return verify(i,S,V,C);
    );
    if i == 2 then (
        C = curveOnS 1;
        V = random({{1},{1},{2}},C);
        return verify(i,S,V,C);
    );
    if i == 3 then (
        C = ⋃ {L0,curveOnS 1,curveOnS 1,curveOnS 1};
        V = random({{2},{2},{2}},C);
        return verify(i,S,V,C);
    );
    if i == 4 then (
        C = curveOnS 3;
        V = random({{1},{2},{2}},C);
        return verify(i,S,V,C);
    );
    if i == 5 then (
        C = curveOnB 2;
        D = curveOnS 2;
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi S;
        return verify(i,B,V,C);
    );
    if i == 6 then (
        C = curveOnS 1;
        V = random({{1},{1},{1}},C);
        return verify(i,S,V,C);
    );
    if i == 7 then (
        C = curveOnS 3;
        D = curveOnS 3;
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi S;
        return verify(i,S,V,C);
    );
    if i == 8 then (
        C = curveOnB 1;
        D = random({{1},{1},{1},{1}},0_(PP_K^5));
        V = random({{1},{1},{2}},D);
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi V;
        return verify(i,B,V,C);
    );
    if i == 9 then return verify(i,S,random({{1},{1},{1}},L0),L0);
    if i == 10 then (
        C = curveOnB 4;
        j = rationalMap((parametrize PP_K^(1,4)) << PP_K^5,Dominant=>true);
        (target j).cache#"rationalParametrization" = j;
        D = image j;
        V = random({{1},{2},{2}},D);
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi V;
        return verify(i,B,V,C);
    );
    if i == 11 then (
        C = curveOnB 4;
        p = for i to 1 list point PP_K^2;
        v = rationalMap(p_0 + 2*p_1,3);
        V = image v;
        j = rationalMap((inverse rationalMap((p_1)_(random({2},p_1)))) * v,Dominant=>true);
        (target j).cache#"rationalParametrization" = j;
        D = image j;
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi V;
        return verify(i,B,V,C);
    );
    if i == 12 then (
        C = curveOnS 4;
        V = random({{2},{2},{2}},C);
        return verify(i,S,V,C);
    );
    if i == 13 then (
        C = curveOnS 4;
        p = for i to 9 list point PP_K^2;
        v = rationalMap((⋃ take(p,9)) + 3*p_9,5);
        V = image v;
        j = rationalMap((inverse rationalMap((p_0)_(random({2},⋃{p_0,p_1,p_2,p_9})))) * v,Dominant=>true);
        (target j).cache#"rationalParametrization" = j;
        D = image j;
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi V;
        return verify(i,S,V,C);
    );
    if i == 14 then (
        C = curveOnS 2;
        V = random({{1},{2},{2}},C);
        return verify(i,S,V,C);
    );
    if i == 15 then (
        C = curveOnS 4;
        p = for i to 6 list point PP_K^2;
        v = rationalMap((⋃ take(p,6)) + 2*p_6,4);
        V = image v;
        j = rationalMap((inverse rationalMap((p_0)_(random({2},⋃{p_0,p_1,p_6})))) * v,Dominant=>true);
        (target j).cache#"rationalParametrization" = j;
        D = image j;
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi V;
        return verify(i,S,V,C);
    );
    if i == 16 then (
        C = curveOnS 3;
        p = for i to 9 list point PP_K^2;
        v = rationalMap(⋃ p,4) << PP_K^5;
        V = image v;
        j = (inverse rationalMap((p_0)_(random({2},⋃ take(p,5))))) * v;
        j = rationalMap(j,image j);
        (target j).cache#"rationalParametrization" = j;
        D = image j;
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi V;
        return verify(i,S,V,C);
    );
    if i == 17 then (
        C = curveOnS 3;
        p = for i to 3 list point PP_K^2;
        v = rationalMap(⋃ p,3);
        V = image v;
        j = rationalMap((parametrize random({1},0_(PP_K^2))) * v,Dominant=>true);
        (target j).cache#"rationalParametrization" = j;
        D = image j;
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi V;
        return verify(i,S,V,C);
    );
    if i == 18 then (
        C = curveOnB 5;
        p = for i to 1 list point PP_K^2;
        v = rationalMap(p_0 + 2*p_1,3);
        V = image v;
        j = rationalMap((inverse rationalMap((p_0)_(random({2},p_0)))) * v,Dominant=>true);
        (target j).cache#"rationalParametrization" = j;
        D = image j;
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi V;
        return verify(i,B,V,C);
    );
    if i == 19 then (
        C = curveOnB 4;
        V = PP_K^(2,2);
        v = parametrize V;
        p = point source v;
        j = rationalMap((inverse rationalMap(p_(random({2},p)))) * v,Dominant=>true);
        (target j).cache#"rationalParametrization" = j;
        D = image j;
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi V;
        return verify(i,B,V,C);
    );
    if i == 20 then (
        C = curveOnS 4;
        V = PP_K^(2,2);
        v = parametrize V;
        p = point source v;
        j = rationalMap((inverse rationalMap(p_(random({2},p)))) * v,Dominant=>true);
        (target j).cache#"rationalParametrization" = j;
        D = image j;
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi V;
        return verify(i,S,V,C);
    );
    if i == 21 then (
        C = curveOnS 4;
        p = for i to 8 list point PP_K^2;
        v = rationalMap(⋃ p,4);
        V = image v;
        j = rationalMap((inverse rationalMap((p_0)_(random({2},⋃ take(p,4))))) * v,Dominant=>true);
        (target j).cache#"rationalParametrization" = j;
        D = image j;
        phi = findIsomorphism(D,C,Verify=>o.Verify);
        V = phi V;
        return verify(i,S,V,C);
    );
);

GMtables (Ring,String) := o -> (K,name) -> ( -- store all data in a file
F := openOut (name|".dat");
F <<"-- file created automatically using: GMtables("|toExternalString K|",\""|name|"\",Verify=>"<<(o.Verify)<<"); date: "|(toString get "!date")<<endl;
F <<"GMtables ZZ := o -> j -> ("<<endl;
F << "    x := gens ring PP_("<<(toExternalString K)<<")^5;"<<endl;
close F;
local A;
x := gens ring PP_K^5;
for i from 1 to 21 do (
   A = GMtables(i,K,Verify=>o.Verify);
   F = openOutAppend (name|".dat");
   F << "    if j == "<<i<<" then return (projectiveVariety("<<toString ideal A_0<<",Saturate=>false,MinimalGenerators=>false),"<<endl<<"                           projectiveVariety("<<toString ideal A_1<<",Saturate=>false,MinimalGenerators=>false),"<<endl<<"                           projectiveVariety("<<toString ideal A_2<<",Saturate=>false,MinimalGenerators=>false));"<<endl;
   close F;
);
F = openOutAppend (name|".dat");
F << ");"<<endl<<endl;
close F;
);

GMtables ZZ := o -> i -> (
    if i < 1 or i > 21 then error "expected integer between 1 and 21";
    try value get "data_examples.dat" else error("file \"data_examples.dat\" not found. You can make it using GMtables(K,\"data_examples\")");
    GMtables i
);

GMtables (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := o -> (B,V,C) -> (
    if not ((dim B == 2 or dim B == 3) and degree B == dim B + 1 and dim V == 2 and dim C == 1 and ring ambient C === ring ambient V and ring ambient C === ring ambient B) then error "invalid input for GMtables";
    psi := legacyRationalMap(ideal B,Dominant=>2);
    if o.Verify then <<"-- constructing random GM fourfold from the triple..."<<endl;
    X := gushelMukaiFourfold(psi ideal V,InputCheck=>(if o.Verify then 10 else 0),Verbose=>true);
    if o.Verify then <<"-- GM fourfold correctly constructed."<<endl;
    if not o.Verify then return X;
    <<"-- recognizing fourfold..."<<endl;
    i := position(labelsOfCasesOfTable1,l -> l === recognize X);
    if i === null then error "something went wrong";
    i = i+1;
    <<"-- done (got case "<<i<<" of Table 1)"<<endl;
    <<"-- calculating discriminant..."<<endl;
    describe X;
    (a,b) := last cycleClass X;
    d := discriminant X;
    D := toString d;
    if d % 8 == 2 then (
        if even(a+b) and odd(b) then D = D|"(')"
        else
            if odd(a+b) and even(b) then D = D|"('')"
            else error "internal error encountered"
    );
    <<"-- done (got "<<D<<")"<<endl;
    <<"-- running parameterCount..."<<endl;
    (c,h) := parameterCount(X,Verbose=>true);
    <<"-- parameterCount successfully terminated (got: "<<(c,h)<<")"<<endl;
    S := surface X;
    T := "Case "|toString(i)|"/21 of Table 1 in arXiv:2002.07026:"|newline|"deg(S) = "|toString(degree S)|", g(S) = "|toString(sectionalGenus S);
    T = T|", K_S^2 = "|toString(12*(euler hilbertPolynomial S) - (eulerCharacteristic S));
    T = T|", class in G(1,4) = "|toString(first cycleClass X)|","|newline|"codim in M_4 = "|toString(c)|", discriminant = "|D;
    T = T|","|newline|"h^0(I_{S,Y}(2)) = "|toString(h_0)|", h^0(N_{S,Y}) = "|toString(h_1)|", h^0(N_{S,X}) = "|toString(h_2);
    << endl << "-- *** --" << endl << T << endl << "-- *** --"<<endl;
    return X;
);

fourfoldFromTriple = method(Options => {InputCheck => 1, Verbose => true});
fourfoldFromTriple (ZZ,VisibleList) := o -> (i,E) -> (
    psi := legacyRationalMap(ideal E_0,Dominant=>2);
    X := gushelMukaiFourfold(psi ideal E_1,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    X.cache#(surface X,"label") = labelsOfCasesOfTable1_(i-1);
    return X;
);

------------------------------------------------------------------------
----------- GM fourfolds from curves on surfaces in PP^6 ---------------
------------------------------------------------------------------------

makeGMfromCurveOnSurfaceInP6 = method(Options => {InputCheck => 1, Verbose => true, "Gluing" => "cubic scroll", Degrees => hashTable{1=>(1,infinity),2=>(0,infinity),3=>(0,1)}});
makeGMfromCurveOnSurfaceInP6 EmbeddedProjectiveVariety := o -> C -> (
    S := ambientVariety C;
    if not (dim C == 1 and dim S == 2 and dim ambient S == 6) then error "expected a curve on a surface in PP^6";
    B := if o#"Gluing" === "cubic scroll"
         then glueScroll C
         else if o#"Gluing" === "quartic scroll"
         then glueScroll' C
         else error "the option \"Gluing\" expects \"cubic scroll\" or \"quartic scroll\"";
    psi := rationalMap B;
    psi' := if S.cache#?"rationalParametrization" then (parametrize S) * psi else psi|S;
    H := image(1,psi');
    if codim H == 0 then (if o.Verbose then (<<"got surface in GG(1,4) ⊂ PP^9 with linear span of dimension 9"<<endl); error "expected linear span of dimension at most 8");
    if numgens ideal H > o.Degrees#1_1 then error "request on the degrees is not satisfied";
    -- V := if char coefficientRing C <= 65521 then image(psi',"F4") else image psi';
    V := image psi';
    if o.Verbose then <<"got surface in GG(1,4) ⊂ PP^9 with ideal generated in degrees "<<generatorDegreesString V<<endl;
    degs := flatten degrees ideal V;
    if codim H == 1 and # select(degs,d -> d == 2) < 6 then error "the surface in G(1,4) is not contained in any GM fourfold";
    if # select(degs,d -> d > 3) > 0 or
       # select(degs,d -> d == 2) < o.Degrees#2_0 or # select(degs,d -> d == 2) > o.Degrees#2_1 or
       # select(degs,d -> d == 3) < o.Degrees#3_0 or # select(degs,d -> d == 3) > o.Degrees#3_1
    then error "request on the degrees is not satisfied";
    if o.InputCheck >= 2 then (
        if isIsomorphism rationalMap(psi|S,V) then (
            if S.cache#?"FiniteNumberOfNodes" and S.cache#"FiniteNumberOfNodes" == 0 then (V.cache#"top" = V; V.cache#"singularLocus" = 0_V);
            if S.cache#?"FiniteNumberOfNodes" and S.cache#"FiniteNumberOfNodes" > 0 then V.cache#"FiniteNumberOfNodes" = S.cache#"FiniteNumberOfNodes";
            V.cache#"euler" = eulerCharacteristic S;
            if o.Verbose then <<"isomorphism between surface in PP^6 and surface in GG(1,4): YES"<<endl;
        ) else (if o.Verbose then <<"isomorphism between surface in PP^6 and surface in GG(1,4): NO"<<endl);
    );
    X := gushelMukaiFourfold(V%image(psi,2),InputCheck=>o.InputCheck);
    X.cache#"Construction" = (B,C);
    return X;
);

glueScroll = method(); -- glue P^1xP^2 along a curve
glueScroll EmbeddedProjectiveVariety := C -> (
    if not (dim C == 1 and dim ambientVariety C == 2 and dim ambient C == 6) then error "expected a curve on a surface in PP^6";
    if not((degree C <= 5 and sectionalGenus C == 0) or (degree C == 5 and sectionalGenus C == 1)) then error "not implemented yet: expected a rational curve of degree at most 5 or an elliptic curve of degree 5";
    K := coefficientRing C;
    (p,L,s) := CubicScroll K;
    E := image s;
    local D;
    if degree C == 5 and sectionalGenus C == 0 then (
        D = image(PP_K^(1,3) << source s);
        D = ((point D) ===> (point L)) D;
        E = (s(D) ===> C) E;
    );
    if degree C == 5 and sectionalGenus C == 1 then (
        f := super parametrize ambientVariety C;
        g := f|(f^* C);
        H := random(1,linearSpan C);
        pr := inverse parametrize H;
        g = g * pr;
        j := inverse rationalMap((linearSpan {g point source g,g point source g})_(image g),Dominant=>true);
        B := image((legacyRationalMap lift(matrix j,ring ambient source j)) * inverse pr);
        if not(dim B == 2 and degree B == 3 and sectionalGenus B == 0 and isSubset(C,B)) then error "something went wrong";
        E = (random(1,0_E) * E ===> B) E;
    );
    if degree C == 4 and sectionalGenus C == 0 then (
        D = random({{2},{1}},0_(source s));
        assert(dim(D*(baseLocus s)) == -1);
        E = (s(D) ===> C) E;
    );
    if degree C == 3 and sectionalGenus C == 0 then (
        E = (E * random({{1},{1}},0_E) ===> C) E;
    );
    if degree C == 2 and sectionalGenus C == 0 then (
        D = random({{1},{1}},0_(source s));
        assert(dim(D*(baseLocus s)) == -1);
        E = (s(D) ===> C) E;
    );
    if degree C == 1 and sectionalGenus C == 0 then (
        D = random({{1},{1}},point L);
        assert(dim(D*(baseLocus s)) == 0);
        E = (s(D) ===> C) E;
    );
    if not(dim E == 3 and degree E == 3 and isSubset(C,E)) then error "something went wrong";
    E
);

glueScroll' = method(); -- glue quartic scroll fourfold along a curve
glueScroll' EmbeddedProjectiveVariety := C -> (
    if not (dim C == 1 and dim ambientVariety C == 2 and dim ambient C == 6) then error "expected a curve on a surface in PP^6";
    if not(degree C <= 6 and sectionalGenus C == 0) then error "not implemented yet: expected rational curve of degree at most 6";
    K := coefficientRing C;
    (P,s) := QuarticScroll K;
    E := image s;
    local D;
    if degree C == 6 and sectionalGenus C == 0 then (
        D = image(PP_K^(1,3) << source s);
        D = (sum(4,i -> point D) ===> sum(P,point)) D;
        E = (s(D) ===> C) E;
    );
    if degree C == 5 and sectionalGenus C == 0 then (
        D = image(PP_K^(1,3) << source s);
        D = (sum(3,i -> point D) ===> sum {point P_0,point P_0,point P_1}) D;
        E = (s(D) ===> C) E;
    );
    if degree C == 4 and sectionalGenus C == 0 then (
        D = image(PP_K^(1,3) << source s);
        D = (sum(4,i -> point D) ===> sum {point P_0,point P_0,point P_1,point P_2}) D;
        E = (s(D) ===> C) E;
    );
    if degree C == 3 and sectionalGenus C == 0 then (
        D = random({2:{1},{2}},0_(source s));
        D = (sum(3,i -> point D) ===> sum {point P_0,point P_1,point P_2}) D;
        E = (s(D) ===> C) E;
    );
    if degree C == 2 and sectionalGenus C == 0 then (
        D = random({2:{1},{2}},0_(source s));
        D = (sum(2,i -> point D) ===> sum {point P_0,point P_0}) D;
        E = (s(D) ===> C) E;
    );
    if degree C == 1 and sectionalGenus C == 0 then (
        D = random({3:{1}},point P_0);
        E = (s(D) ===> C) E;
    );
    if not(dim E == 4 and degree E == 4 and isSubset(C,E)) then error "something went wrong";
    E
);

CubicScroll = memoize(K -> (
    s := (rationalMap segre parametrize(PP_K^1 ** PP_K^2)) << PP_K^6;
    p := (baseLocus s)\top baseLocus s;
    L := top baseLocus s;
    assert(baseLocus s == L + p and dim(L*p) == -1 and dim L == 1 and degree L == 1 and dim p == 0 and degree p == 1);
    (p,L,s)
));

QuarticScroll = memoize(K -> (
    b := super parametrize(PP_K[1,1,1,1]);
    b = b * rationalMap point target b;
    P0 := ((baseLocus b)\(support baseLocus b))\(support baseLocus b);
    (P1,P2,P3) := toSequence decompose((baseLocus b)\\P0);
    P := {P0,P1,P2,P3};
    assert(⋃ {3*P_0,P_1,P_2,P_3} == baseLocus b);
    assert(dim(P0*P1)==1 and dim(P0*P2)==1 and dim(P0*P3)==1);
    assert(all(P,L -> degree L == 1 and dim L == 2));
    (P,b)
));

gushelMukaiFourfold (Array,Array,String,Thing) := o -> (a,b,s,nK) -> (
    if #a =!= #b then error "expected two arrays of the same length";
    if s =!= "cubic scroll" and s =!= "quartic scroll" then error "expected string to be \"cubic scroll\" or \"quartic scroll\"";
    (n,K) := if instance(nK,ZZ) then (nK,ZZ/65521) else if instance(nK,Ring) then (0,nK) else if instance(nK,VisibleList) and #nK==2 then (nK_0,nK_1) else error "not valid input";
    C := (surface(a,K,NumNodes=>n,ambient=>6)).cache#"takeCurve" (first b,toList take(b,-(#b-1)));
    makeGMfromCurveOnSurfaceInP6(C,InputCheck=>o.InputCheck,Verbose=>o.Verbose,"Gluing"=>s)
);
gushelMukaiFourfold (Array,Array,String) := o -> (a,b,s) -> gushelMukaiFourfold(a,b,s,(0,ZZ/65521),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
gushelMukaiFourfold (Array,Array,Thing) := o -> (a,b,nK) -> gushelMukaiFourfold(a,b,"cubic scroll",nK,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
gushelMukaiFourfold (Array,Array) := o -> (a,b) -> gushelMukaiFourfold(a,b,"cubic scroll",(0,ZZ/65521),InputCheck=>o.InputCheck,Verbose=>o.Verbose);

------------------------------------------------------------------------
------------- Rational surfaces in Grassmannians of lines --------------
------------------------------------------------------------------------

invariantsOfPlaneLinearSystem = L -> (
    m := flatten apply(#L-1,i -> toList(L_(i+1):(i+1)));
    (L_0^2 - sum(m,x -> x^2),binomial(L_0-1,2) - sum(m,x -> binomial(x,2)),binomial(L_0+2,2) - sum(m,x -> binomial(x+1,2)))
);

plueckerFormsFromCokernelBundle = (G,P,L,pts,b,verb) -> (
    K := coefficientRing G;
    R := ring P;
    n := dim G#"ProjectiveSpace";
    e := first L;
    W := apply(select(pts,p -> first p == 2),last);
    T := select(pts,p -> first p != 2);
    w := #W;
    rs := apply(T,p -> (first p) % 3);
    mult := apply(3,k -> apply(#T,j -> (first T_j) // 3 + (if (k - sum take(rs,j) + 3*#T) % 3 < rs_j then 1 else 0)));
    fat := m -> (sel := select(#T,j -> m_j > 0); if #sel == 0 then 0_P else ⋃ apply(sel,j -> m_j * (last T_j)));
    WW := if w == 0 then 0_P else ⋃ W;
    dot := (k,l,dk,dl) -> dk*dl - sum(#T,j -> (mult_k_j) * (mult_l_j));
    local d2;
    cands := sort flatten flatten for dN from 0 to (e-3)//2 list for d0 from dN+1 to e-dN-2 list for d1 from dN+1 to e-dN-2 list (
        d2 = e + dN - d0 - d1;
        if d2 <= dN or dot(0,1,d0,d1) + dot(0,2,d0,d2) + dot(1,2,d1,d2) - dN*e - w != b then continue;
        ((d0-dN)^2 + (d1-dN)^2 + (d2-dN)^2,dN,{d0,d1,d2})
    );
    cross := v -> matrix{{0,-v_(2,0),v_(1,0)},{v_(2,0),0,-v_(0,0)},{-v_(1,0),v_(0,0),0}};
    ev := q -> matrix{toList coordinates q};
    lb := (d,m) -> concatenate(if d == 1 then "L" else (toString d)|"L",apply(#T,j -> if m_j == 0 then "" else "-"|(if m_j > 1 then toString m_j else "")|"E_"|(toString(j+1))));
    local dN; local dd; local c; local bB; local Nk; local s; local u;
    for cand in cands do (
        (dN,dd) = (cand_1,cand_2);
        if any(3,k -> #basisMem({dd_k - dN},fat(mult_k)) == 0) then continue;
        c = transpose matrix{apply(3,k -> sum(basisMem({dd_k - dN},fat(mult_k)),f -> random(K) * f))};
        bB = apply(3,k -> matrix{basisMem({dd_k},fat(mult_k))});
        Nk = if w == 0 then id_(K^(sum(bB,numColumns))) else gens ker matrix apply(W,q -> {cross(sub(c,ev q)) * directSum apply(bB,f -> sub(f,ev q))});
        s = numColumns Nk - binomial(dN+2,2);
        if s < n+1 or any(3,k -> #basisMem({dd_k},fat(mult_k) + WW) > s - n) then continue;
        if verb then (
            <<"-- E = coker(phi: O(B_0) -> O(B_1)+O(B_2)+O(B_3))"|(if w > 0 then " twisted down at the "|(toString w)|" double points" else "")|", where B_0 = "|(if dN == 0 then "0" else lb(dN,toList(#T:0)))|" and (B_1,B_2,B_3) = ("|(lb(dd_0,mult_0))|","|(lb(dd_1,mult_1))|","|(lb(dd_2,mult_2))|")"|(if #T == 1 then ", with E_1 over the other base point" else if #T > 1 then ", with "|(if #T <= 3 then demark(",",apply(#T,j -> "E_"|(toString(j+1)))) else "E_1,...,E_"|(toString(#T)))|" over the other base points" else "")<<endl;
            <<"-- the Pluecker coordinates are the minors det(phi,u_i,u_j), with u_0,...,u_"|(toString n)|" general sections of O(B_1)+O(B_2)+O(B_3)"|(if w > 0 then " proportional to phi at the double points" else "")<<endl;
        );
        u = apply(n+1,i -> (directSum bB) * sub(Nk * random(K^(numColumns Nk),K^1),R));
        return apply(gens ring ambient G,x -> (ij -> det(c | u_(ij_0) | u_(ij_1))) last baseName x);
    );
);

surfaceInGrassmannianFromPlueckerForms = (p,R,G,L,ab,r,verb,fail) -> (
    n := dim G#"ProjectiveSpace";
    (D,g,h) := invariantsOfPlaneLinearSystem L;
    if sub(gens ideal G,matrix{p}) != 0 then error "internal error encountered: the Pluecker relations are not satisfied";
    phi := rationalMap {map(R,ring ambient G,matrix{p})};
    S := image phi;
    if not (dim S == 2 and degree S == D and sectionalGenus S == g and euler hilbertPolynomial S == 1) then return fail("the construction did not give an embedding of the surface "|(toString L)|" into G(1,"|(toString n)|"); try another class");
    if eulerCharacteristic S != 3 + r then return fail("the linear system "|(toString L)|" contracts some curves of the blow-up of the plane at its base points");
    if verb then <<"-- got surface of degree "|(toString D)|" and sectional genus "|(toString g)|" in G(1,"|(toString n)|") with linear span of dimension "|(toString dim linearSpan S)<<endl;
    makeSubvariety(S,G,Verify=>true);
    cS := cycleClass S;
    if toSequence flatten entries lift(transpose last coefficients(cS,Monomials=>vars ring cS),ZZ) != ab then return fail("something went wrong: the surface has class "|(toString cS));
    if verb then <<"-- class in G(1,"|(toString n)|") verified: "|(toString cS)<<endl;
    S.cache#"rationalParametrization" = rationalMap(phi,S);
    S.cache#"linear system on PP^2" = L;
    if dim linearSpan S >= 5 then S.cache#"FiniteNumberOfNodes" = 0;
    S
);

surfaceInGrassmannian = (L,G,ab,verb,raiseError) -> (
    L = numbersOfBasePoints L;
    if not (#L > 0 and all(L,i -> instance(i,ZZ) and i >= 0) and first L > 0) then error "expected a list of nonnegative integers with positive first entry";
    if not instance(verb,Boolean) then error "option Verbose expects true or false";
    if G#"dimLinearSpaces" != 1 then error "not implemented yet: surfaces in Grassmannians of linear subspaces of dimension at least 2";
    n := dim G#"ProjectiveSpace";
    if n < 3 then error "expected the Grassmannian of lines of a projective space of dimension at least 3";
    K := coefficientRing G;
    e := first L;
    (D,g,h) := invariantsOfPlaneLinearSystem L;
    if ab === null then ab = (D-g-1,g+1);
    if not (instance(ab,VisibleList) and #ab == 2 and all(ab,i -> instance(i,ZZ) and i >= 0) and sum toList ab == D) then error("expected a class (a,b) given by two nonnegative integers with a + b = "|(toString D)|", the degree of the surface");
    (a,b) := toSequence ab;
    fail := msg -> if raiseError then error msg else msg;
    if 0 < b and b == g and e < 4 then return fail("no surface of class "|(toString (a,b))|" is obtained in this way");
    if h - b < 2 or (h - b == 2 and b != D) then return fail("expected b <= "|(toString(h-3))|(if h-2 == D then " or b = "|(toString D) else ""));
    if verb then <<"-- surface "|(toString L)|" of degree "|(toString D)|" and sectional genus "|(toString g)|", with class "|(toString (a,b))|" in G(1,"|(toString n)|")"<<endl;
    P := PP_K^2;
    pts := flatten for i from 1 to #L-1 list for j from 1 to L_i list (i,point P);
    if 0 < b and b < g then (
        f := plueckerFormsFromCokernelBundle(G,P,L,pts,b,verb);
        if f === null then return fail("unable to construct a surface of class "|(toString (a,b))|": for 0 < b < g a suitable cokernel of O(B_0) -> O(B_1)+O(B_2)+O(B_3) is needed, and none was found");
        return surfaceInGrassmannianFromPlueckerForms(f,ring P,G,L,(a,b),#pts,verb,fail);
    );
    B := if #pts == 0 then 0_P else ⋃ apply(pts,p -> p_0 * p_1);
    w := basisMem({e},B);
    if #w != h then return fail("expected the linear system to have dimension "|(toString h)|", but it has dimension "|(toString(#w)));
    local Z;
    if b == 0 or b > g then (
        Z = if b == 0 then 0_P else ⋃ apply(b,i -> point P);
        if verb then <<(if b == 0 then "-- the surface is mapped to the lines joining a point to the points of a projection of the surface" else "-- "|(toString b)|" general points in the plane give the lines of the surface contained in a hyperplane")<<endl;
    ) else (
        pts2 := select(pts,p -> p_0 >= 2);
        B' := if #pts2 == 0 then 0_P else ⋃ apply(pts2,p -> (p_0 - 1) * p_1);
        Z' := if b == 1 then 0_P else ⋃ apply(b-1,i -> point P);
        if not (#basisMem({e-3},B') == g and #basisMem({e-3},B' + Z') == 1) then return fail "unable to find the adjoint curve required for b = g";
        Z = Z' + point random(e-3,B' + Z');
        if verb then <<"-- "|(toString(b-1))|" general points in the plane and one point on the adjoint curve through them give the lines of the surface contained in a hyperplane"<<endl;
    );
    BZ := B + Z;
    if #basisMem({e},BZ) != h - b then return fail "the points do not impose independent conditions on the linear system";
    F := apply(n,i -> (ideal random(e,BZ))_0);
    R := ring P;
    mons := basis(2*e,R);
    x0 := select(gens ring ambient G,x -> first last baseName x == 0);
    y := select(gens ring ambient G,x -> first last baseName x != 0);
    s := map(R,ring ambient G,apply(gens ring ambient G,x -> if member(x,x0) then F_(last last baseName x - 1) else 0_R));
    rels := select(flatten entries gens ideal G,r -> sub(r,apply(x0,x -> x => 0)) == 0);
    A := matrix apply(rels,r -> apply(y,u -> lift(last coefficients(matrix{apply(w,t -> (s diff(u,r)) * t)},Monomials=>mons),K)));
    N := mingens ker A;
    if verb then <<"-- the linear Pluecker relations have a "|(toString numColumns N)|"-dimensional space of solutions, containing the "|(toString n)|"-dimensional space of the trivial ones"<<endl;
    if b > 0 and numColumns N <= n then return fail("unable to construct a surface of class "|(toString (a,b))|": only trivial solutions found");
    v := N * random(K^(numColumns N),K^1);
    p := apply(gens ring ambient G,x -> if member(x,x0) then s x else (i -> (matrix{w} * v^{h*i .. h*i+h-1})_(0,0)) position(y,u -> u == x));
    surfaceInGrassmannianFromPlueckerForms(p,R,G,L,(a,b),#pts,verb,fail)
);

verboseOptionOfSurfaceInGrassmannian = opt -> (
    o := toList opt;
    if not (#o == 2 and first o === Verbose) then error "Verbose is the only available option for surface(VisibleList,GrassmannianVariety)";
    last o
);

surface (VisibleList,GrassmannianVariety,VisibleList,Option) := (L,G,ab,opt) -> surfaceInGrassmannian(L,G,ab,verboseOptionOfSurfaceInGrassmannian opt,true);
surface (VisibleList,GrassmannianVariety,Option) := (L,G,opt) -> surfaceInGrassmannian(L,G,null,verboseOptionOfSurfaceInGrassmannian opt,true);
surface (VisibleList,GrassmannianVariety,VisibleList) := (L,G,ab) -> surfaceInGrassmannian(L,G,ab,false,true);
surface (VisibleList,GrassmannianVariety) := (L,G) -> surfaceInGrassmannian(L,G,null,false,true);

------------------------------------------------------------------------
---------------------- Construction of GM examples ---------------------
------------------------------------------------------------------------

exampleGMFourfold = method(TypicalValue => GushelMukaiFourfold, Options => {InputCheck => 1, Verbose => true});
exampleGMFourfold (ZZ,Ring) := o -> (i,K) -> (
    if not (1 <= i and i <= 39) then error "GM example out of range: expected an integer between 1 and 39";
    L := {null,
({4,8},(5,3)),
({3,4},(3,2)),
({5,7,0,1},(5,4)),
({1},(1,0)),
({2,1},(2,1)),
({4,5,1},(4,3)),
({4,7},(6,3)),
({1},(0,1)),
({3,0,1},(2,3)),
({5,6,0,1},(6,4)),
({5,7,2},(6,4)),
({3,3},(4,2)),
({4,4,1},(4,4)),
({4,4,1},(5,3)),
({4,6},(5,5)),
({5,9,1},(7,5)),
({2},(3,1)),
({3,3},(3,3)),
({4,7},(5,4)),
({5,6,2},(7,4)),
({3,0,1},(3,2)),
({3,2},(5,2)),
({3,2},(3,4)),
({4,3,1},(6,3)),
({5,6,2},(6,5)),
({4,0,0,1},(4,3)),
({4,6},(6,4)),
({6,2,6},(6,4)),
({2},(2,2)),
({6,4,5},(7,5)),
({4,3,1},(5,4)),
({6,1,6},(6,5)),
({3,2},(4,3)),
({3,1},(5,3)),
({7,0,9},(9,4)),
({7,0,7,1},(8,4)),
({7,3,8},(9,5)),
({8,0,8,2},(9,5)),
({7,0,9},(8,5))};
    if o.Verbose then << "-- constructing example n. " << i << ", specialFourfold surface(" << toString first L_i << ",GG(K,1,4)," << toString last L_i << ")" << endl;
    gushelMukaiFourfold(surface(first L_i,GG(K,1,4),last L_i),InputCheck=>o.InputCheck,Verbose=>o.Verbose)
);
