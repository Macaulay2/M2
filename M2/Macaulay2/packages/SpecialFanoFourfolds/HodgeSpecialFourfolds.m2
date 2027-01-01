
------------------------------------------------------------------------
----------------------- Hodge-special fourfolds ------------------------
------------------------------------------------------------------------

HodgeSpecialFourfold = new Type of EmbeddedProjectiveVariety;

globalAssignment HodgeSpecialFourfold;

HodgeSpecialFourfold.synonym = "Hodge-special fourfold";

inputCheckMessage = "option InputCheck expects an integer i >= -1; the larger i is, the more checks are done on the input, and the more expensive they are:"|newline|"-1: no check;"|newline|"0: only basic checks, such as that the surface is contained in the fourfold;"|newline|"1 (default): in addition, the smoothness of the fourfold;"|newline|"2 or more: further checks, mainly on the singularities and on the irreducibility of the surface";

specialFourfold = method(TypicalValue => HodgeSpecialFourfold, Options => {NumNodes => null, InputCheck => 1, Verbose => false});

specialFourfold (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := o -> (S,X,V) -> (
    if not (ring ideal S === ring ideal X and ring ideal X === ring ideal V) then error "expected varieties in the same ambient space";
    if dim X != 4 then error "expected a fourfold";
    if not (dim V == 5 and isSubset(X,V)) then error "expected a fivefold containing the fourfold";
    if dim S != 2 then error "expected a surface";
    if dim ambient X == 9 and degrees X == {({2},10)} and codim V == 4 and degrees V == {({2},9)} and degree V == 6 then return verraFourfold(S,X,V,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim ambient X == 11 and degrees X == {({2},19)} and codim V == 6 and degrees V == {({2},18)} and degree V == 10 then return bidegree22Fourfold(S,X,V,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim ambient X == 5 and degrees X == {({3},1)} and codim V == 0 then return cubicFourfold(S,X,NumNodes=>o.NumNodes,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    i := o.InputCheck;
    if not(instance(i,ZZ) and i >= -1) then error inputCheckMessage;
    if dim ambient X == 8 and degrees X == {({2},6)} and codim V == 3 and degrees V == {({2},5)} and degree V == 5 then (
        if i >= 0 and not isSmooth V then error "the ambient fivefold is not smooth";
        GM := gushelMukaiFourfold(S,X,InputCheck=>i,Verbose=>o.Verbose);
        X.cache#"AmbientFivefold" = V;
        return GM;
    );
    if i >= 0 then (
        if not isSubset(S,X) then error "the given surface is not contained in the fourfold";
        if not isSmooth V then error "the ambient fivefold is not smooth";
    );
    if i >= 1 then if not isSmooth X then error "expected a smooth fourfold";
    if i >= 2 then (
        if not isSmooth S then error "expected a smooth surface";
        if o.Verbose then <<"-- smoothness of the surface verified (assuming equidimensionality)"<<endl;
    );
    if i >= 4 then (
        if S != top S then error "expected an irreducible reduced surface";
        if o.Verbose then <<"-- equidimensionality of the surface verified"<<endl;
    );
    Fourfold := new HodgeSpecialFourfold from X;
    if Fourfold#?"SurfaceContainedInTheFourfold" then Fourfold#"SurfaceContainedInTheFourfold" = prepend(S,Fourfold#"SurfaceContainedInTheFourfold") else Fourfold#"SurfaceContainedInTheFourfold" = {S};
    X.cache#"AmbientFivefold" = V;
    if dim ambient X == 7 and degrees X == {({2},3)} and codim V == 2 and degrees V == {({2},2)} then Fourfold = new IntersectionOfThreeQuadricsInP7 from Fourfold;
    Fourfold
);

specialFourfold (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := o -> (S,X) -> (
    if ring ideal S =!= ring ideal X then error "expected varieties in the same ambient space";
    if dim S != 2 then error "expected a surface";
    if dim X == 4 and dim ambient X == 5 and degrees X == {({3},1)} and degree X == 3 then return cubicFourfold(S,X,NumNodes=>o.NumNodes,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim X == 4 and dim ambient X == 8 and degrees X == {({2},6)} and degree X == 10 then return gushelMukaiFourfold(S,X,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim X == 4 and dim ambient X == 9 and degrees X == {({2},10)} and degree X == 12 and dim varietyDefinedBylinearSyzygies X == 5 then return verraFourfold(S,X,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim X == 5 and (degrees X == {({2},2)} or degrees X == {({3},1)}) then return specialFourfold(S,X * random(2,S),X,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim X == 5 and dim ambient X == 9 and degrees X == {({2},9)} and degree X == 6 then return verraFourfold(S,X * random(2,S),X,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim X == 4 and dim ambient X == 11 and degrees X == {({2},19)} and degree X == 20 then return bidegree22Fourfold(S,X,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim X == 5 and dim ambient X == 11 and degrees X == {({2},18)} and degree X == 10 then return bidegree22Fourfold(S,X * random(2,S),X,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim X != 4 then error "expected a fourfold";
    if dim ambient X == 7 and degrees X == {({2},3)} and degree X == 8 then return specialFourfold(S,X,if X.cache#?"AmbientFivefold" then X.cache#"AmbientFivefold" else random({{2},{2}},X),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim ambient X == 6 and degrees X == {({2},1),({3},1)} and degree X == 6 then return specialFourfold(S,X,if X.cache#?"AmbientFivefold" then X.cache#"AmbientFivefold" else random(3,X),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim ambient X == 5 and degrees X == {({4},1)} and degree X == 4 then return specialFourfold(S,X,ambient X,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if not(instance(o.InputCheck,ZZ) and o.InputCheck >= -1) then error inputCheckMessage;
    if o.InputCheck >= 0 then if not isSubset(S,X) then error "the given surface is not contained in the fourfold";
    if o.InputCheck >= 1 then if not isSmooth X then error "expected a smooth fourfold";
    Fourfold := new HodgeSpecialFourfold from X;
    if Fourfold#?"SurfaceContainedInTheFourfold" then Fourfold#"SurfaceContainedInTheFourfold" = prepend(S,Fourfold#"SurfaceContainedInTheFourfold") else Fourfold#"SurfaceContainedInTheFourfold" = {S};
    Fourfold
);

specialFourfold (Ideal,Ideal) := o -> (idS,idX) -> specialFourfold(projectiveVariety idS,projectiveVariety idX,NumNodes=>o.NumNodes,InputCheck=>o.InputCheck,Verbose=>o.Verbose);

specialFourfold (Ideal,RingElement) := o -> (idS,C) -> specialFourfold(idS,ideal C,NumNodes=>o.NumNodes,InputCheck=>o.InputCheck,Verbose=>o.Verbose);

specialFourfold EmbeddedProjectiveVariety := o -> S -> (
    if dim S == 4 then (
        if S#?"SurfaceContainedInTheFourfold" then
            return specialFourfold(first S#"SurfaceContainedInTheFourfold",S,InputCheck=>o.InputCheck,Verbose=>o.Verbose)
        else
            return specialFourfold(S * random({2:{1}},0_S),S,InputCheck=>o.InputCheck,Verbose=>o.Verbose)
    );
    if dim S != 2 then error "expected a surface";
    if dim ambient S == 5 then return cubicFourfold(S,NumNodes=>o.NumNodes,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim ambient S == 6 then return specialFourfold(S,random({{2},{3}},S),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim ambient S == 7 then return specialFourfold(S,random({{2},{2},{2}},S),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim ambient S == 9 and member(dim ambientVariety S,{4,5}) then return verraFourfold(S,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim ambient S == 11 and member(dim ambientVariety S,{4,5}) then return bidegree22Fourfold(S,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if dim ambient S == 8 or dim ambientVariety S == 5 or dim ambientVariety S == 6 then return gushelMukaiFourfold(S,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    error "no valid input provided";
);

specialFourfold MultiprojectiveVariety := o -> S -> (
    if shape S === {2,2} then return verraFourfold(S,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    if shape S === {2,3} then return bidegree22Fourfold(S,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    error "expected a surface in a projective space, in PP^2 x PP^2 or in PP^2 x PP^3";
);

specialFourfold (MultiprojectiveVariety,MultiprojectiveVariety) := o -> (S,X) -> (
    if shape S === {2,3} then return bidegree22Fourfold(S,X,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    error "expected a surface and a hypersurface of bidegree (2,2) in PP^2 x PP^3, or varieties in a projective space";
);

specialFourfold Ideal := o -> idS -> specialFourfold(makeSubvariety idS,NumNodes=>o.NumNodes,InputCheck=>o.InputCheck,Verbose=>o.Verbose);

specialFourfold (String,Ring) := o -> (str,K) -> (
    if substring(0,6,str) === "Verra-" then (
        i := value substring(6,str);
        if instance(i,ZZ) then return exampleVerraFourfold(i,K,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    );
    if substring(0,5,str) === "DSCF-" then (
        j := value substring(5,str);
        if instance(j,ZZ) then return exampleDSCFourfoldC8(j,K,Verbose=>o.Verbose);
    );
    if match("^GM-[0-9]+$",str) then return exampleGMFourfold(value substring(3,str),K,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    try return gushelMukaiFourfold(str,K,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    try return cubicFourfold(str,K,NumNodes=>o.NumNodes,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
    local X; local S;
    if str === "plane in PP^7" then (
        X = specialFourfold(surface({1},K,ambient=>7),InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        assert(recognize X === "planeInPP7");
        return X;
    );
    if str === "internal projection of K3 surface of genus 8" then (
        G := GG(K,1,5);
        G = (parametrize random({6:{1}},0_G))^^ G;
        X = specialFourfold((rationalMap point G) G,InputCheck=>o.InputCheck,Verbose=>o.Verbose);
        assert(recognize X === "internal-projection-K3-genus-8");
        return X;
    );
    error ///input string not recognized; permitted strings are:
*** Cubic fourfolds ***
"quartic scroll",
"3-nodal septic scroll",
"one-nodal septic del Pezzo surface",
"6-nodal octic scroll",
"general cubic 4-fold of discriminant 32",
"general cubic 4-fold of discriminant 38",
"general cubic 4-fold of discriminant 42",
"8-nodal nonic scroll",
"general cubic 4-fold of discriminant 44",
"cubic 4-fold of discriminant 48"
*** GM fourfolds ***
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
"triple projection of K3 surface of degree 26"
*** Complete intersections of 3 quadrics in PP^7 ***
"plane in PP^7",
"internal projection of K3 surface of genus 8"
*** Doubly special cubic fourfolds ***
"DSCF-1","DSCF-2",...,"DSCF-40"
*** Verra fourfolds ***
"Verra-1","Verra-2",...,"Verra-51"///;
);

specialFourfold String := o -> str -> specialFourfold(str,if PP.ring === null then ZZ/65521 else PP.ring,NumNodes=>o.NumNodes,InputCheck=>o.InputCheck,Verbose=>o.Verbose);

specialFourfold (String,ZZ) := o -> (str,i) -> (prebuiltExamplesOfRationalFourfolds()) (str,i);

netTexDescription HodgeSpecialFourfold := o -> X -> (
    if o#"UseName" and hasAttribute(X,ReverseDictionary) then return (
        toString getAttribute(X,ReverseDictionary),
        texMath getAttribute(X,ReverseDictionary)
    );
    S := surface X;
    local netStr; local texStr; local M;
    if o#"Short" then (
        netStr = shortDescriptionFourfold(X,false);
        texStr = texMath shortDescriptionFourfoldTeX(X,false);
        if compStatusLatticeDisc X >= 2 then (
            M = X.cache#(S,"LatticeIntersectionMatrix");
            netStr = netStr | " of lattice discriminant " | (toString det M);
            texStr = texStr | "\\text{ of lattice discriminant }" | (texMath det M);
        );
        return (netStr,texStr);
    );
    (netX,texX) := netTexDescription projectiveVariety ring X;
    netS := surfaceDescription(9,S);
    texS := last netTexDescription(S,"Ambient"=>false,"NumericalInvariants"=>true);
    netStr = net("fourfold: " | netX);
    texStr = "\\begin{aligned}&\\text{fourfold: }" | texX;
    if X.cache#?"AmbientFivefold" and X.cache#"AmbientFivefold" != ambient X then (
        F := X.cache#"AmbientFivefold";
        (netF,texF) := netTexDescription F;
        netStr = netStr || net("ambient fivefold: " | netF);
        texStr = texStr | newline | "\\\\&\\text{ambient fivefold: }" | texF;
    );
    netStr = netStr || net("surface: " | netS);
    texStr = texStr | newline | "\\\\&\\text{surface: }" | texS;
    if compStatusLatticeDisc X >= 2 then (
        M = X.cache#(S,"LatticeIntersectionMatrix");
        netStr = netStr || net "lattice discriminant:";
        netStr = netStr || ((net "det(") | (net M) | net(") = " | (toString det M)));
        texStr = texStr | newline | "\\\\&\\text{lattice discriminant:}";
        texStr = texStr | newline | "\\\\&\\det" | (texMath M) | " = " | (texMath det M);
    );
    (netStr,texStr | "\\end{aligned}")
);

describe HodgeSpecialFourfold := X -> (
    S := surface X;
    (netHead,texHead) := if dim ambient X == 4 then (
        ("Four-dimensional projective space","\\text{Four-dimensional projective space}")
    ) else if degrees X == {({2},3)} then (
        ("Complete intersection of three quadrics in PP^7","\\text{Complete intersection of three quadrics in }\\mathbb{P}^{7}")
    ) else if degrees X == {({2},1),({3},1)} then (
        ("Complete intersection of type (2,3) in PP^6","\\text{Complete intersection of type }(2,3)\\text{ in }\\mathbb{P}^{6}")
    ) else if degrees X == {({4},1)} then (
        ("Quartic hypersurface in PP^5","\\text{Quartic hypersurface in }\\mathbb{P}^{5}")
    ) else (
        ("Hodge-special fourfold in PP^" | (toString dim ambient X),"\\text{Hodge-special fourfold in }\\mathbb{P}^{" | (texMath dim ambient X) | "}")
    );
    netDescr := netHead;
    texDescr := "\\begin{aligned}&" | texHead;
    a := flatten degrees ideal X;
    r := codim X;
    if r > 0 and #a == r then (
        disc := discriminant X;
        A := X.cache#(S,"LatticeIntersectionMatrix");
        netDescr = netDescr || ((net("of discriminant " | (toString disc) | " = det(")) | (net A) | (net ")"));
        texDescr = texDescr | newline | "\\\\&\\text{of discriminant }" | (texMath disc) | " = \\det" | (texMath A);
    );
    (netS,texS) := netTexDescription(S,"Ambient"=>false,"NumericalInvariants"=>true,"Indent"=>0);
    netDescr = netDescr || ("containing a " | netS);
    texDescr = texDescr | newline | "\\\\&\\text{containing a }" | texS;
    if X.cache#?(S,"parameterCount") then (
        (w,xyz) := X.cache#(S,"parameterCount");
        (x,y,z) := xyz;
        netDescr = netDescr || ("Parameter count: " | (toString w) | " = " | (toString(w+y+(x-1)-z)) | " - (" | (toString y) | " + " | (toString(x-1)) | " - " | (toString z) | ")");
        texDescr = texDescr | newline | "\\\\&\\text{Parameter count: }" | (texMath w) | " = " | (texMath(w+y+(x-1)-z)) | " - (" | (texMath y) | " + " | (texMath(x-1)) | " - " | (texMath z) | ")";
    );
    if X.cache#?"CustomData" then netDescr = netDescr || (toString X.cache#"CustomData");
    netTexMath(netDescr,texDescr | "\\end{aligned}")
);

shortDescriptionFourfold = method();
shortDescriptionFourfold (HodgeSpecialFourfold,Boolean) := (X,UseAttribute) -> (
    if UseAttribute and hasAttribute(X,ReverseDictionary) then return toString getAttribute(X,ReverseDictionary);
    "Hodge-special fourfold"
);
shortDescriptionFourfold HodgeSpecialFourfold := X -> shortDescriptionFourfold(X,true);

shortDescriptionFourfoldTeX = method(TypicalValue => ShortTeX);
shortDescriptionFourfoldTeX (HodgeSpecialFourfold,Boolean) := (X,UseAttribute) -> (
    if UseAttribute and hasAttribute(X,ReverseDictionary) then return shortTeX texMath getAttribute(X,ReverseDictionary);
    shortTeX "\\text{Hodge-special fourfold}"
);
shortDescriptionFourfoldTeX HodgeSpecialFourfold := X -> shortDescriptionFourfoldTeX(X,true);

ambientFivefold = method(TypicalValue => EmbeddedProjectiveVariety);

ambientFivefold HodgeSpecialFourfold := X -> (
    if X.cache#?"AmbientFivefold" then return X.cache#"AmbientFivefold";
    if codim X == 1 then return X.cache#"AmbientFivefold" = ambient X;
    if instance(X,GushelMukaiFourfold) then return X.cache#"AmbientFivefold" = varietyDefinedBylinearSyzygies X;
    error "no ambient fivefold found";
);

associatedMapFromFivefold = X -> (
    if (surface X).cache#?("AssociatedMapFromFivefold",ambientFivefold X) then return (surface X).cache#("AssociatedMapFromFivefold",ambientFivefold X);
    if dim ambient X == 5 then return (surface X).cache#("AssociatedMapFromFivefold",ambientFivefold X) = legacyRationalMap(ideal surface X,degreeHypersurface X);
    if degreeHypersurface X == 2 then (
        S := ideal surface X;
        J1 := select(S_*,s -> degree s == {1});
        if #J1 > 0 then J1 = (ideal J1) * (ideal vars ring S) else J1 = ideal ring S;
        J2 := select(S_*,s -> degree s == {2});
        if #J2 > 0 then J2 = ideal J2 else J2 = ideal ring S;
        return (surface X).cache#("AssociatedMapFromFivefold",ambientFivefold X) = legacyRationalMap trim sub(J1+J2,ring ambientFivefold X);
    );
    (surface X).cache#("AssociatedMapFromFivefold",ambientFivefold X) = legacyRationalMap(idealOfSubvariety((surface X)%(ambientFivefold X)),degreeHypersurface X)
);

map HodgeSpecialFourfold := o -> X -> associatedMapFromFivefold X;

imageOfAssociatedMap = method();
imageOfAssociatedMap HodgeSpecialFourfold := X -> (
    f := map X;
    if f#"idealImage" =!= null then return image f;
    lab := if X.cache#?(surface X,"label") then X.cache#(surface X,"label") else "NotRecognized";
    if lab === "C42" then forceImage(f,image(f,3))
    else if lab === "FarkasVerra" or (lab =!= "NotRecognized" and numgens target f - 1 > 15) then forceImage(f,image(f,2));
    ch := char coefficientRing X;
    if (coefficientRing X === ZZ/ch and ch <= 65521) then image(f,"F4") else image f
);

degreeHypersurface = method();
degreeHypersurface HodgeSpecialFourfold := X -> (
    if instance(X,CubicFourfold) then return 3;
    if instance(X,GushelMukaiFourfold) or instance(X,IntersectionOfThreeQuadricsInP7) or instance(X,VerraFourfold) then return 2;
    I := flatten degrees trim sub(ideal X,ring ambientFivefold X);
    if #I != 1 then error "degree is not defined";
    first I
);

recognize = method();
recognize HodgeSpecialFourfold := X -> (
    if instance(X,DoublySpecialCubicFourfold) then return recognizeDSCF X;
    if X.cache#?(surface X,"label") then return X.cache#(surface X,"label");
    if instance(X,CubicFourfold) then return X.cache#(surface X,"label") = recognizeCubicFourfold X;
    if instance(X,GushelMukaiFourfold) then return X.cache#(surface X,"label") = recognizeGMFourfold X;
    if instance(X,IntersectionOfThreeQuadricsInP7) then return X.cache#(surface X,"label") = recognize3QuadricsP7 X;
    if instance(X,VerraFourfold) then return X.cache#(surface X,"label") = recognizeVerraFourfold X;
    "NotRecognized"
);

fourfoldID = method();
fourfoldID HodgeSpecialFourfold := X -> (
    r := recognize X;
    local v;
    if instance(X,DoublySpecialCubicFourfold) then (
        if substring(0,8,r) === "DSCF-V1-" then (
            v = value substring(8,recognize X);
            if instance(v,ZZ) then return v;
        );
        return;
    );
    if instance(X,VerraFourfold) then (
        if substring(0,9,r) === "VERRA-V1-" then (
            v = value substring(9,recognize X);
            if instance(v,ZZ) then return v;
        );
        return;
    );
    if instance(X,GushelMukaiFourfold) then (
        if instance(r,String) and substring(0,6,r) === "GM-V1-" then (
            v = value substring(6,recognize X);
            if instance(v,ZZ) then return v;
        );
        return;
    );
);

HodgeSpecialFourfold ? HodgeSpecialFourfold := (X,Y) -> (
    if not uniform {X,Y} then return incomparable;
    try (dX,dY) := (discriminant X,discriminant Y) else return incomparable;
    if dX < dY then return symbol <;
    if dX > dY then return symbol >;
    if instance(X,GushelMukaiFourfold) and instance(Y,GushelMukaiFourfold) and dX == dY and dX % 8 == 2 then (
        (a,b) := last cycleClass X; (a',b') := last cycleClass Y;
        if (even(a+b) and odd(b)) and (odd(a'+b') and even(b')) then return symbol <;
        if (odd(a+b) and even(b)) and (even(a'+b') and odd(b')) then return symbol >;
    );
    if X.cache#?(surface X,"parameterCount") and (not Y.cache#?(surface Y,"parameterCount")) then return symbol <;
    if (not X.cache#?(surface X,"parameterCount")) and Y.cache#?(surface Y,"parameterCount") then return symbol >;
    if X.cache#?(surface X,"parameterCount") and Y.cache#?(surface Y,"parameterCount") then (
        if first X.cache#(surface X,"parameterCount") < first Y.cache#(surface Y,"parameterCount") then return symbol <;
        if first X.cache#(surface X,"parameterCount") > first Y.cache#(surface Y,"parameterCount") then return symbol >;
    );
    if degree surface X < degree surface Y then return symbol <;
    if degree surface X > degree surface Y then return symbol >;
    if sectionalGenus surface X < sectionalGenus surface Y then return symbol <;
    if sectionalGenus surface X > sectionalGenus surface Y then return symbol >;
    if (surface X).cache#?"linear system on PP^2" and (surface Y).cache#?"linear system on PP^2" then (
        if (surface X).cache#"linear system on PP^2" < (surface Y).cache#"linear system on PP^2" then return symbol <;
        if (surface X).cache#"linear system on PP^2" > (surface Y).cache#"linear system on PP^2" then return symbol >;
    );
    if (surface X).cache#?"PlaneRepresentation" and (surface Y).cache#?"PlaneRepresentation" then (
        if (surface X).cache#"PlaneRepresentation" < (surface Y).cache#"PlaneRepresentation" then return symbol <;
        if (surface X).cache#"PlaneRepresentation" > (surface Y).cache#"PlaneRepresentation" then return symbol >;
    );
    if ring ambient X === ring ambient Y and ideal X == ideal Y and surface X == surface Y then return symbol ==;
    incomparable
);

parameterCount = method(Options => {Verbose => false})

parameterCount (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := o -> (S,X) -> (
    if (not o.Verbose) and X.cache#?(S,"parameterCount") then return X.cache#(S,"parameterCount");
    isSing := true;
    if S.cache#?"isSmooth" then isSing = not isSmooth S else (
        if S.cache#?"singularLocus" or S.cache#?"nonSaturatedSingularLocus" then isSing = dim singLocus S >= 0 else (
            if S.cache#?"FiniteNumberOfNodes" then isSing = numberNodes S >= 1;
        );
    );
    if ring ambient S =!= ring ambient X then error "expected varieties in the same ambient space";
    c := codim X;
    if not (# degrees X == 1 and last first degrees X == c) then error "the second argument must be a complete intersection of hypersurfaces of the same degree";
    d := first first first degrees X;
    r := dim S;
    if r <= 0 then error "the first argument must be a positive dimensional scheme";
    if not isSubset(S,X) then error "expected the first scheme to be a subscheme of the second one";
    if o.Verbose then << "-- S: " << net(? S) << endl;
    if o.Verbose then << "-- X: " << net(? projectiveVariety ring X) << endl;
    n := dim ambient S;
    N := normalSheaf(S,ambient S);
    if isSing then (
        if o.Verbose then << "-- (assumption: dim Ext^1(I_{S,P^" << n << "},O_S) = 0)" << endl;
    ) else (
    --   h1N := rankHH(1,N);
    --   if o.Verbose then <<"h^1(N_{S,P^"|toString(n)|"}) = "|toString(h1N)<<endl;
    --   if h1N != 0 then <<"--warning: condition not satisfied: h^1(N_{S,P^"|toString(n)|"}) = 0"<<endl;
        if o.Verbose then << "-- (assumption: h^1(N_{S,P^" << n << "}) = 0)" << endl;
    );
    h0N := rankHH(0,N);
    if o.Verbose then << "-- h^0(N_{S,P^" << n << "}) = " << h0N << endl << flush;
     ------------------------------
    -- If h^1(O_S(d)) == 0, h^3(O_S(d)) == 0,..., and h^0(I_S(d)) == h^0(O_(P^n)(d)) - \chi(O_S(d)) for a particular S,
    -- then we have h^0(I_S(d)) == h^0(O_(P^n)(d)) - \chi(O_S(d)) for the generic S.
    -- Indeed, let S be generic.
    -- h^0(I_S(d)) = h^0(O_(P^n)(d)) - h^0(O_S(d)) + h^1(I_S(d))
    --            >= h^0(O_(P^n)(d)) - h^0(O_S(d))
    --             = h^0(O_(P^n)(d)) - \chi(O_S(d)) - h^1(O_S(d)) + h^2(O_S(d)) - h^3(O_S(d)) + ...
    --            >= h^0(O_(P^n)(d)) - \chi(O_S(d)) - h^1(O_S(d)) - h^3(O_S(d)) - ...
    -- (by semicontinuity we have h^1(O_S(d))=0, h^3(O_S(d))=0,...)
    --             = h^0(O_(P^n)(d)) - \chi(O_S(d))
    -- (by semicontinuity we have h^0(O_(P^n)(d)) - \chi(O_S(d)) >= h^0(I_S(d)))
    --            >= h^0(I_S(d))
    ------------------------------
    OS := OO_(variety S);
    h1OSd := for j from 1 to r list if odd j then rank HH^j (OS(d)) else continue;
    if unique h1OSd =!= {0} then error("condition not satisfied: h^(2j-1)(O_S(" | (toString d) | ")) = 0");
    m := # basisMem({d},S);
    m' := binomial(n+d,d) - ((hilbertPolynomial S) d);
    if m != m' then error("condition not satisfied: h^0(I_{S,P^" | (toString n) | "}(" | (toString d) | ")) == h^0(O_(P^" | (toString n) | ")(" | (toString d)|")) - χ(O_S(" | (toString d) | "))");
    if o.Verbose then (
        << "-- ";
        for j from 1 to r do if odd j then << "h^" << j << "(O_S(" << d << ")) = 0, ";
        << "and h^0(I_{S,P^" << n << "}(" << d << ")) = " << m << " = h^0(O_(P^" << n << ")(" << d << ")) - χ(O_S(" << d << "));" << endl;
        << "-- in particular, h^0(I_{S,P^" << n << "}(" << d << ")) is minimal" << endl;
    );
    M := c*(m-c); -- dim GG(c-1,m-1)
    if c > 1 and o.Verbose then << "-- dim GG(" << (c-1) << "," << (m-1) << ") = " << M << endl;
    if o.Verbose then << "-- h^0(N_{S,P^" << n << "}) + " << (if c > 1 then "dim GG(" | toString(c-1) | "," | toString(m-1) | ")" else toString(m-1)) << " = " << (h0N + M) << endl;
    NX := normalSheaf(S,X);
    h0NX := rankHH(0,NX);
    if o.Verbose then << "-- h^0(N_{S,X}) = " << h0NX << endl;
    if o.Verbose then << "-- dim{[X] : S ⊂ X} >= " << (h0N + M - h0NX) << endl;
    if o.Verbose then << (if c > 1 then "-- dim GG(" | toString(c-1) | ",P(H^0(O_(P^" | toString(n) | ")(" | toString(d) | ")))) = " else "-- dim P(H^0(O_(P^" | toString(n) | ")(" | toString(d) |"))) = ") << (c * (binomial(n+d,d) - c)) << endl;
    w := c * (binomial(n+d,d) - c) - (h0N + M - h0NX);
    if o.Verbose then << "-- codim{[X] : S ⊂ X} <= " << w << endl;
    if X.cache#?(S,"parameterCount") and X.cache#(S,"parameterCount") =!= (w,(m,h0N,h0NX)) then error "internal error encountered in parameterCount: cached and computed values differ";
    X.cache#(S,"parameterCount") = (w,(m,h0N,h0NX))
);

parameterCount HodgeSpecialFourfold := o -> X -> (
    S := surface X;
    if (not o.Verbose) and X.cache#?(S,"parameterCount") then return X.cache#(S,"parameterCount");
    Y := ambientFivefold X;
    a := degreeHypersurface X;
    if o.Verbose then << "-- S: " << net(? S) << endl;
    if o.Verbose then << "-- X: " << net(? projectiveVariety ring X) << endl;
    if o.Verbose then << "-- Y: " << net(? Y) << endl;
    if o.Verbose then << "-- X is a hypersurface of degree " << a << " in Y and contains S" << endl;
    N := normalSheaf(S,Y);
    h1N := rankHH(1,N);
    if o.Verbose then << "-- h^1(N_{S,Y}) = " << h1N << endl;
    if h1N != 0 then error "condition not satisfied: h^1(N_{S,Y}) = 0";
    h0N := rankHH(0,N);
    if o.Verbose then << "-- h^0(N_{S,Y}) = " << h0N << endl << flush;
    m := numgens ambient target map X;
    OS := OO_(variety S);
    h1OSa := rank HH^1 (OS(a));
    if h1OSa != 0 then error("condition not satisfied: h^1(O_S(" | (toString a) | ")) = 0");
    Amb := rank HH^0 OO_(variety Y)(a);
    m' := Amb - ((hilbertPolynomial S) a);
    if m != m' then error("condition not satisfied: h^0(I_{S,Y}(" | (toString a) | ")) == h^0(O_Y(" | (toString a) | ")) - χ(O_S(" | (toString a) | "))");
    if o.Verbose then (
        << "-- h^1(O_S(" << a << ")) = 0, ";
        << "and h^0(I_{S,Y}(" << a << ")) = " << m << " = h^0(O_Y(" << a << ")) - χ(O_S(" << a << "));" << endl;
        << "-- in particular, h^0(I_{S,Y}(" << a << ")) is minimal" << endl;
    );
    if o.Verbose then << "-- h^0(N_{S,Y}) + " << (m-1) << " = " << (h0N + m - 1) << endl;
    NX := normalSheaf(S,X);
    h0NX := rankHH(0,NX);
    if o.Verbose then << "-- h^0(N_{S,X}) = " << h0NX << endl;
    if o.Verbose then << "-- dim{[X] : S ⊂ X ⊂ Y} >= " << (h0N + m - 1 - h0NX) << endl;
    if o.Verbose then << "-- dim P(H^0(O_Y(" << a << "))) = " << (Amb - 1) << endl;
    w := Amb - 1 - (h0N + m - 1 - h0NX);
    if o.Verbose then << "-- codim{[X] : S ⊂ X ⊂ Y} <= " << w << endl;
    if o.Verbose and instance(X,IntersectionOfThreeQuadricsInP7) then infoAboutParameterCountInAmbientP7(w,(m,h0N,h0NX));
    if X.cache#?(S,"parameterCount") and X.cache#(S,"parameterCount") =!= (w,(m,h0N,h0NX)) then error "internal error encountered in parameterCount: cached and computed values differ";
    X.cache#(S,"parameterCount") = (w,(m,h0N,h0NX))
);

CoherentSheafOnEmbeddedProjectiveVariety = new Type of CoherentSheaf;
projectiveVariety CoherentSheafOnEmbeddedProjectiveVariety := o -> F -> F.variety.cache#"embedded projective variety";
CoherentSheafOnEmbeddedProjectiveVariety#{Standard,AfterPrint} = CoherentSheafOnEmbeddedProjectiveVariety#{Standard,AfterNoPrint} = F -> (<< endl << concatenate(interpreterDepth:"o") << lineNumber << " : Coherent sheaf on " << projectiveVariety F << endl);
CoherentSheafOnEmbeddedProjectiveVariety#{WebApp,AfterPrint} = CoherentSheafOnEmbeddedProjectiveVariety#{WebApp,AfterNoPrint} = F -> customWebAppAfterPrint("Coherent sheaf on ", projectiveVariety F);

normalSheaf = method(TypicalValue => CoherentSheaf);
normalSheaf MultiprojectiveVariety := normalSheaf EmbeddedProjectiveVariety := X -> (
    if X.cache#?("normalSheaf",ambientVariety X) then return X.cache#("normalSheaf",ambientVariety X);
    I := idealOfSubvariety X;
    R := (ring I)/I;
    N := sheaf Hom((module I) ** R,R);
    if N.variety.ring =!= R then error "internal error encountered";
    N.variety.cache#"embedded projective variety" = X;
    X.cache#("normalSheaf",ambientVariety X) = new CoherentSheafOnEmbeddedProjectiveVariety from N
);
normalSheaf (MultiprojectiveVariety,MultiprojectiveVariety) := normalSheaf (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := (X,Y) -> (
    Z := ambientVariety X;
    N := normalSheaf makeSubvariety(X,Y);
    makeSubvariety(X,Z);
    N
);

normalSheafVanishingAlong = method(TypicalValue => CoherentSheaf);
normalSheafVanishingAlong (MultiprojectiveVariety,MultiprojectiveVariety,MultiprojectiveVariety) := normalSheafVanishingAlong (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := (X,Y,Z) -> (
    -- sheaf Hom(I_{Y/Z}, I_{X/Y}): sections of N_{Y/Z} vanishing along X
    -- (first-order deformations of Y inside Z that leave X fixed)
    if Y.cache#?("normalSheafVanishingAlong",X,Z) then return Y.cache#("normalSheafVanishingAlong",X,Z);
    if not (isSubset(X,Y) and isSubset(Y,Z)) then error "expected a triple of nested varieties";
    Z0 := ambientVariety Y;
    I := idealOfSubvariety makeSubvariety(Y,Z);
    R := (ring I)/I;
    J := sub(ideal X,R);
    N := sheaf Hom((module I) ** R,module J);
    makeSubvariety(Y,Z0);
    if N.variety.ring =!= R then error "internal error encountered";
    N.variety.cache#"embedded projective variety" = Y;
    Y.cache#("normalSheafVanishingAlong",X,Z) = new CoherentSheafOnEmbeddedProjectiveVariety from N
);

rankHH = method();
rankHH (ZZ,CoherentSheafOnEmbeddedProjectiveVariety) := (i,F) -> (
    X := projectiveVariety F;
    if X.cache#?("rank HH",i,F) then return X.cache#("rank HH",i,F);
    X.cache#("rank HH",i,F) = rank HH^i F
);

unirationalParametrization = method();
unirationalParametrization HodgeSpecialFourfold := (cacheValue "unirationalParametrization") (X -> (
    error "not implemented yet";
));

RationalMap | HodgeSpecialFourfold := (Phi,X) -> (
    k := if instance(X,DoublySpecialCubicFourfold) then (surfaces X)|("restrictionOfMap",Phi) else (surface X,"restrictionOfMap",Phi);
    if X.cache#?k then return X.cache#k;
    k' := ("restrictionOfMap",Phi);
    shared := if X.cache#?k' then X.cache#k' else null;
    remove(X.cache,k');
    f := (lookup(symbol |,RationalMap,EmbeddedProjectiveVariety))(Phi,X);
    if shared =!= null then X.cache#k' = shared else remove(X.cache,k');
    X.cache#k = f
);

parametrize HodgeSpecialFourfold := X -> (
    if X.cache#?"rationalParametrization" then return X.cache#"rationalParametrization";
    Psi := fanoMap X;
    X.cache#"rationalParametrization" = inverse3(Psi|X)
);

surface = method(TypicalValue => EmbeddedProjectiveVariety);

surface HodgeSpecialFourfold := X -> first X#"SurfaceContainedInTheFourfold";

surface (VisibleList,Ring,Option,Option) := (L,K,oN,oA) -> (
    oN = toList oN; oA = toList oA;
    if first oN === ambient and first oA === NumNodes then (oN,oA) = (oA,oN);
    if first oN =!= NumNodes or first oA =!= ambient then error "NumNodes and ambient are the only available options for surface(VisibleList)";
    if #L > 0 and instance(first L,Array) then return surfaceFromListedBasePoints(L,K,last oN,last oA);
    if not (#L>0 and all(L,i->instance(i,ZZ) and i>=0)) then error "expected a list of nonnegative integers";
    P := for i from 1 to #L-1 list for j from 1 to L_i list (i,point PP_K^2);
    B := if #L==1 or all(take(L,-(#L-1)),i->i==0) then 0_(PP_K^2) else ⋃ apply(flatten P,p -> p_0 * p_1);
    f := rationalMap(B,L_0,Dominant=>true);
    if last oN > 0 then f = f * rationalMap((linearSpan apply(last oN,i -> point linearSpan {f point source f,f point source f}))_(target f),Dominant=>true);
    if last oA =!= null then f = rationalMap(f << PP_K^(last oA),Dominant=>true);
    S := target f;
    S.cache#"rationalParametrization" = f;
    S.cache#"linear system on PP^2" = L;
    if dim linearSpan S >= 5 and last oN >= 0 then S.cache#"FiniteNumberOfNodes" = last oN;
    S.cache#"takeCurve" = ((D,d) -> (
        if not(instance(D,ZZ) and D>0) then error "expected a positive integer for the degree of a plane curve";
        if not (instance(d,VisibleList) and #d==#L-1 and all(#d,i->instance(d_i,ZZ) and d_i>=0 and d_i<=L_(i+1)))
        then error("expected a list of "|toString(#L-1)|" nonnegative integers representing a curve on the surface"|toString(L));
        local C; local pt;
        if sum toList d == 0 then (
            pt = point PP_K^2;
            C = random(D,pt);
        ) else (
            pts := flatten for a to #d-1 list take(apply(P_a,last),d_a);
            C = random(D,⋃ pts);
            pt = first pts;
        );
        if D == 2 then C.cache#"rationalParametrization" = inverse(rationalMap(pt%C,1),Verify=>true);
        fC := f C;
        makeSubvariety(fC,S,Verify=>true);
        if not (dim fC == 1 and degree fC == D*L_0 - sum(#d,i->(i+1)*d_i)) then error "something went wrong when taking the curve";
        fC.cache#"plane representation" = (D,d);
        if D <= 2 then fC.cache#"rationalParametrization" = check rationalMap((parametrize C)*f,fC);
        return fC;
    ));
    return S;
);

numbersOfBasePoints = L -> (
    if not (#L > 0 and instance(first L,Array)) then return toList L;
    if #(first L) != 1 then error "expected [a], with a positive integer, as first entry of the list";
    M := flatten apply(drop(toList L,1),x -> if instance(x,Sequence) then toList x else {x});
    if not all(M,m -> instance(m,ZZ) and m >= 0) then error "expected nonnegative integers as multiplicities of the base points";
    prepend(first first L,apply(max append(M,0),k -> number(M,m -> m == k+1)))
);

surfaceFromListedBasePoints = (L,K,numNodes,amb) -> (
    D := toSequence first L;
    if not (member(#D,{1,2}) and all(D,d -> instance(d,ZZ) and d >= 1)) then error "expected [d] or [d1,d2], with positive integers, as first entry of the list";
    M := flatten apply(drop(toList L,1),x -> if instance(x,Sequence) and (#D == 1 or all(x,y -> instance(y,Sequence))) then toList x else {x});
    if #D == 1 then return surface(numbersOfBasePoints L,K,NumNodes=>numNodes,ambient=>amb);
    if not all(M,p -> instance(p,Sequence) and #p == 2 and all(p,m -> instance(m,ZZ) and m >= 0)) then error "expected pairs of nonnegative integers as multiplicities of the base points";
    if numNodes =!= 0 then error "the option NumNodes is not available for surfaces in a product of projective spaces";
    if amb === null then amb = {2,2};
    if not (instance(amb,VisibleList) and #amb == 2 and all(amb,n -> instance(n,ZZ) and n >= 2)) then error "expected ambient => {n,m}, with integers n,m >= 2, for surfaces in PP^n x PP^m";
    surfaceInPnxPm(D,M,K,toList amb)
);

surface (VisibleList,Ring,Option) := (L,K,opt) -> (
    o := first toList opt;
    if o === ambient
    then return surface(L,K,NumNodes=>0,opt)
    else if o === NumNodes
    then return surface(L,K,opt,ambient=>null);
    error "NumNodes and ambient are the only available options for surface(VisibleList)";
);
surface(VisibleList,Option,Option) := (L,opt1,opt2) -> surface(L,if PP.ring === null then ZZ/65521 else PP.ring,opt1,opt2);
surface(VisibleList,Option) := (L,opt) -> surface(L,if PP.ring === null then ZZ/65521 else PP.ring,opt);
surface (VisibleList,Ring) := (L,K) -> surface(L,K,NumNodes=>0,ambient=>null);
surface List := L -> surface(L,if PP.ring === null then ZZ/65521 else PP.ring,NumNodes=>0,ambient=>null);

clean HodgeSpecialFourfold := X -> (
    K := coefficientRing X;
    x := local x;
    n := dim ambient X;
    R := K[x_0..x_n];
    S := surface X;
    S' := Var sub(sub(ideal S,vars R),vars ring ambient X);
    X' := Var sub(sub(ideal X,vars R),vars ring ambient X);
    V' := Var sub(sub(ideal ambientFivefold X,vars R),vars ring ambient X);
    if S.cache#?"euler" then S'.cache#"euler" = S.cache#"euler";
    if S.cache#?"FiniteNumberOfNodes" then S'.cache#"FiniteNumberOfNodes" = S.cache#"FiniteNumberOfNodes";
    specialFourfold(S',X',V',InputCheck=>0)
);

HodgeSpecialFourfold ** Ring := (X,K) -> (
    if not isField K then error "expected a field";
    S := (surface X) ** K;
    if (surface X).cache#?"FiniteNumberOfNodes" and (not S.cache#?"FiniteNumberOfNodes") then S.cache#"FiniteNumberOfNodes" = (surface X).cache#"FiniteNumberOfNodes";
    if (surface X).cache#?"euler" and (not S.cache#?"euler") then S.cache#"euler" = (surface X).cache#"euler";
    specialFourfold(S,(projectiveVariety ring X) ** K,(ambientFivefold X) ** K,InputCheck=>0)
);

random HodgeSpecialFourfold := o -> X -> (
    X' := specialFourfold(surface X,random(degreeHypersurface X,surface X) * ambientFivefold X,ambientFivefold X,InputCheck=>-1);
    if X.cache#?(surface X,"label") and (not X'.cache#?(surface X',"label")) then X'.cache#(surface X',"label") = X.cache#(surface X,"label");
    X'
);

toExternalString HodgeSpecialFourfold := X -> (
    ringStringData := (n,K,var,ringName) -> (
        strR := ringName | " := Grass(0," | toString n | ",K,Variable=>\"" | var | "\"); " | var | " := gens " | ringName | ";";
        R := Grass(0,n,K,Variable=>var);
        toRing := method();
        toRing Ideal := I -> toString sub(I,vars R);
        toRing EmbeddedProjectiveVariety := S -> "projectiveVariety(" | toRing ideal S | ",MinimalGenerators=>false,Saturate=>false)";
        toRing RationalMap := Psi -> toString entries sub(matrix Psi,vars R);
        toRing LegacyRationalMap := psi -> toString flatten entries sub(matrix psi,vars R);
        (strR,toRing)
    );
    ringP2AlreadyExported := false;
    toStringCacheSurface := (S,surfaceName) -> (
        s := "";
        if S.cache#?"euler" then s = s | surfaceName | ///.cache#"euler" = /// | toString euler S | ";" | newline;
        if S.cache#?"FiniteNumberOfNodes" then s = s | surfaceName | ///.cache#"FiniteNumberOfNodes" = /// | toString numberNodes S | ";" | newline;
        if S.cache#?"singularLocus" and (S.cache#"singularLocus")#"dimVariety" === -1 then s = s | surfaceName | ///.cache#"singularLocus" = 0_/// | surfaceName | ";" | newline;
        if S.cache#?"top" and S.cache#"top" === S then s = s | surfaceName | ///.cache#"top" = /// | surfaceName | ";" | newline;
        if S.cache#?"linear system on PP^2" then s = s | surfaceName | ///.cache#"linear system on PP^2" = /// | toString S.cache#"linear system on PP^2" | ";" | newline;
        if S.cache#?"ConstructionParameters" then s = s | surfaceName | ///.cache#"ConstructionParameters" = /// | toString S.cache#"ConstructionParameters" | ";" | newline;
        if S.cache#?"PlaneRepresentation" then s = s | surfaceName | ///.cache#"PlaneRepresentation" = /// | toString S.cache#"PlaneRepresentation" | ";" | newline;
        if S.cache#?"rationalParametrization" then (
            (strRingP2,toRingP2) := ringStringData(2,coefficientRing S,"t","ringP2");
            if not ringP2AlreadyExported then (
                s = s | strRingP2 | newline;
                ringP2AlreadyExported = true;
            );
            s = s | surfaceName | ///.cache#"rationalParametrization" = (Hom(projectiveVariety ringP2,/// | surfaceName | ")) " | toRingP2 parametrize S | ";" | newline;
        );
        s
    );
    K := coefficientRing X;
    S := surface X;
    T := if instance(X,DoublySpecialCubicFourfold) then last surfaces X else null;
    headerDate := "";
    try headerDate = " on " | first lines get "!date +%Y-%m-%d_%H-%M";
    s := "-- Fourfold object exported by toExternalString" | headerDate | newline;
    s = s | ///-- needsPackage "SpecialFanoFourfolds";/// | newline;
    s = s | "(o -> (K := " | toExternalString K | ";" | newline;
    (ringAmbientX,toRingAmbientX) := ringStringData(dim ambient X,K,"x","ringAmbientX");
    s = s | ringAmbientX | newline;
    s = s | "S := " | toRingAmbientX S | ";" | newline;
    s = s | toStringCacheSurface(S,"S");
    if instance(X,DoublySpecialCubicFourfold) then (
        s = s | "T := " | toRingAmbientX T | ";" | newline;
        s = s | toStringCacheSurface(T,"T");
    );
    s = s | "X := " | toRingAmbientX X | ";" | newline;
    try ambientFivefold X else return s | "X = specialFourfold(S,X,InputCheck=>0);" | newline | "X))()";
    V := ambientFivefold X;
    if codim V == 0 then (
        s = s | "V := ambient X;" | newline;
    ) else (
        s = s | "V := " | toRingAmbientX V | ";" | newline;
    );
    if V.cache#?"singularLocus" and (V.cache#"singularLocus")#"dimVariety" === -1 then s = s | ///V.cache#"singularLocus" = 0_V;/// | newline;
    if instance(X,DoublySpecialCubicFourfold) then (
        s = s | "X = specialFourfold(S & T,X,NumNodes=>" | toString apply(surfaces X,numberNodes) | ",InputCheck=>0);" | newline;
    ) else if instance(X,CubicFourfold) then (
        s = s | "X = specialFourfold(S,X,NumNodes=>" | toString numberNodes S | ",InputCheck=>0);" | newline;
    ) else if instance(X,GushelMukaiFourfold) then (
        s = s | "X = specialFourfold(S,X,InputCheck=>0);" | newline | ///X.cache#"AmbientFivefold" = V;/// | newline;
    ) else (
        s = s | "X = specialFourfold(S,X,V,InputCheck=>0);" | newline;
    );
    if instance(X,GushelMukaiFourfold) and X.cache#?"toGrass" then (
        mapToG14 := toGrass X;
        if target mapToG14 === GG(K,1,4) then (
            s = s | ///X.cache#"toGrass" = (Hom(X,GG(K,1,4))) /// | toRingAmbientX mapToG14 | ";" | newline;
        );
    );
    if X.cache#?"singularLocus" and (X.cache#"singularLocus")#"dimVariety" === -1 then s = s | ///X.cache#"singularLocus" = 0_X;/// | newline;
    if X.cache#?"CustomData" then s = s | ///X.cache#"CustomData" = /// | "///" | toString X.cache#"CustomData" | "///;" | newline;
    if X.cache#?"CustomData2" then s = s | ///X.cache#"CustomData2" = /// | "///" | toString X.cache#"CustomData2" | "///;" | newline;
    if X.cache#?(S,T,"labelDSCF") then s = s | ///X.cache#(S,T,"labelDSCF") = "/// | toString X.cache#(S,T,"labelDSCF") | "\";" | newline;
    if X.cache#?(S,"label") then (
        lab := X.cache#(S,"label");
        s = s | ///X.cache#(S,"label") = ///;
        s = s | if instance(lab,String) then "\"" | toString lab | "\"" else toString lab;
        s = s | ";" | newline;
    );
    if X.cache#?(S,"parameterCount") then s = s | ///X.cache#(S,"parameterCount") = /// | toString X.cache#(S,"parameterCount") | ";" | newline;
    if X.cache#?(S,"periodParameterCount") then s = s | ///X.cache#(S,"periodParameterCount") = /// | toString X.cache#(S,"periodParameterCount") | ";" | newline;
    if X.cache#?(S,"CustomParameterCount") then s = s | ///X.cache#(S,"CustomParameterCount") = /// | toString X.cache#(S,"CustomParameterCount") | ";" | newline;
    if X.cache#?(S,T,"parameterCount") then s = s | ///X.cache#(S,T,"parameterCount") = /// | toString X.cache#(S,T,"parameterCount") | ";" | newline;
    if S.cache#?("AssociatedMapFromFivefold",V) then (
        mapFromFivefold := map X;
        N := numgens target mapFromFivefold -1;
        if N >= 6 and mapFromFivefold#"idealImage" =!= null then (
            (ringTargetMapFromFivefold,toRingTargetMapFromFivefold) := ringStringData(N,K,"u","ringTargetMapFromFivefold");
            s = s | ringTargetMapFromFivefold | newline;
            s = s | ///S.cache#("AssociatedMapFromFivefold",V) = legacyRationalMap(ring V,ringTargetMapFromFivefold,/// | toRingAmbientX mapFromFivefold | ");" | newline;
            s = s | "forceImage(map X," | toRingTargetMapFromFivefold image mapFromFivefold | ");" | newline;
        );
    );
    if X.cache#?(S,T,"intersection of surface cycles in cubic fourfold") then s = s | ///X.cache#(S,T,"intersection of surface cycles in cubic fourfold") = /// | toString X.cache#(S,T,"intersection of surface cycles in cubic fourfold") | ";" | newline;
    if X.cache#?(S,T,"numberOfResidualPointsInGenericQuadricFiber") then s = s | ///X.cache#(S,T,"numberOfResidualPointsInGenericQuadricFiber") = /// | toString X.cache#(S,T,"numberOfResidualPointsInGenericQuadricFiber") | ";" | newline;
    local mu;
    if instance(X,DoublySpecialCubicFourfold) then (
        if not (S.cache#?("FanoMapDSCF",T) and isFanoMapStandard X) then return s | "X))()";
        mu = fanoRationalMap X;
    ) else (
        if not S.cache#?("fanoMap",V) then return s | "X))()";
        mu = fanoMap X;
        strFanoMapMult := toString (mu#"map").cache#"multiplicityFanoMap";
        mu = rationalMap mu;
    );
    m := dim ambient target mu;
    (ringAmbientW,toRingAmbientW) := ringStringData(m,K,"y","ringAmbientW");
    s = s | ringAmbientW | newline;
    s = s | "mu := (Hom(V,projectiveVariety ringAmbientW)) " | toRingAmbientX mu | ";" | newline;
    if m > 4 then (
        s = s | "forceImage(mu," | toRingAmbientW target mu | ");" | newline;
    ) else (
        s = s | "forceImage(mu,target mu);" | newline;
    );
    s = s | "mu = rationalMap(mu,Dominant=>true);" | newline;
    if instance(X,DoublySpecialCubicFourfold) then (
        s = s | ///mu.cache#"FanoMapType" = "Standard";/// | newline;
        s = s | ///X.cache#"FanoMapType" = "Standard";/// | newline;
        s = s | ///S.cache#("FanoMapDSCF",T) = mu;/// | newline;
        if not mu.cache#?("surfaceDeterminingInverseOfFanoMap",X) then return s | "X))()";
    ) else (
        s = s | "mu = toLegacyRationalMap mu;" | newline;
        s = s | ///(mu#"map").cache#"multiplicityFanoMap" = /// | strFanoMapMult | ";" | newline;
        s = s | ///S.cache#("fanoMap",V) = mu;/// | newline;
        if not S.cache#?("surfaceDeterminingInverseOfFanoMap",ideal X) then return s | "X))()";
    );
    U := surfaceDeterminingInverseOfFanoMap X;
    s = s | "U := " | toRingAmbientW U | ";" | newline;
    s = s | toStringCacheSurface(U,"U");
    if instance(X,DoublySpecialCubicFourfold) then (
        s = s | ///mu.cache#("surfaceDeterminingInverseOfFanoMap",X) = U;/// | newline;
    ) else (
        s = s | ///S.cache#("surfaceDeterminingInverseOfFanoMap",ideal X) = U;/// | newline;
    );
    if U.cache#?"exceptionalCurves" then (
        (L,C) := exceptionalCurves X;
        s = s | "L := " | (if dim L >= 0 then toRingAmbientW L else "0_U") | ";" | newline;
        s = s | "C := " | (if dim C >= 0 then toRingAmbientW C else "0_U") | ";" | newline;
        s = s | ///U.cache#"exceptionalCurves" = (L%U,C%U);/// | newline;
    );
    if U.cache#?"special curves on U" and #(U.cache#"special curves on U") > 0 then (
        s = s | ///U.cache#"special curves on U" = /// | toString apply(U.cache#"special curves on U", D -> "(" | toRingAmbientW D | ")%U") | ";" | newline;
    );
    if U.cache#?"Genus2CurveOnSurfaceU" then s = s | ///U.cache#"Genus2CurveOnSurfaceU" = (/// | toRingAmbientW U.cache#"Genus2CurveOnSurfaceU" | ")%U;" | newline;
    if U.cache#?"strategy for surface U" then s = s | ///U.cache#"strategy for surface U" = "/// | toString U.cache#"strategy for surface U" | "\";" | newline;
    if U.cache#?"birational maps from X to W and from W to X" then (
        eta := last U.cache#"birational maps from X to W and from W to X";
        s = s | "mu' := mu|X;" | newline;
        s = s | "eta := (Hom(target mu',source mu')) " | toRingAmbientW eta | ";" | newline;
        s = s | ///mu'#"inverse" = eta; eta#"inverse" = mu';/// | newline;
        s = s | ///U.cache#"birational maps from X to W and from W to X" = (mu',eta);/// | newline;
    );
    if U.cache#?"Normalization" then (
        normU := rationalMap normalization U;
        z := local z;
        dimAmbNormU := dim ambient source normU;
        ringAmbNormU := K[z_0..z_dimAmbNormU,Degrees=>degrees ring ambient source normU];
        s = s | "z := local z; ringAmbNormU := K[z_0..z_" | toString dimAmbNormU | ",Degrees=>" | toString degrees ringAmbNormU | "];" | newline;
        s = s | "NormU := projectiveVariety(" | toString sub(ideal source normU,vars ringAmbNormU) | ",Saturate=>false);" | newline;
        s = s | ///U.cache#"Normalization" = toLegacyRationalMap((Hom(NormU,U)) /// | toString entries sub(matrix normU,vars ringAmbNormU) | ");" | newline;
    );
    if hasSerializableMapToMinimalK3Surface(U,X) then (
        Psi := U.cache#"MapToMinimalK3Surface";
        (ringAmbientUtilde,toRingAmbientUtilde) := ringStringData(dim ambient target Psi,K,"v","ringAmbientUtilde");
        s = s | ringAmbientUtilde | newline;
        if instance(Psi,VirtualRationalMap) then (
            g := last compositionFactors Psi;
            s = s | ///U.cache#"MapFromNormalizationToMinimalK3Surface" = (Hom(NormU,projectiveVariety ringAmbientUtilde)) /// | toString entries sub(matrix g,vars ringAmbNormU) | ";" | newline;
            s = s | ///forceImage(U.cache#"MapFromNormalizationToMinimalK3Surface",/// | toRingAmbientUtilde image g | ");" | newline;
        ) else (
            s = s | ///U.cache#"MapToMinimalK3Surface" = (Hom(U,projectiveVariety ringAmbientUtilde)) /// | toRingAmbientW Psi | ";" | newline;
            s = s | ///forceImage(U.cache#"MapToMinimalK3Surface",/// | toRingAmbientUtilde image Psi | ");" | newline;
        );
        if (instance(X,VerraFourfold) or instance(X,DoublySpecialCubicFourfold)) and computationStatus X == 4 then (
            pol := latticePolarization polarizedK3surface X;
            s = s | ///X.cache#/// | (if instance(X,VerraFourfold) then ///(S,"LatticePolarizationData")/// else ///(S,T,"LatticePolarizationData")///) | /// = (/// | toRingAmbientUtilde pol#"specialCurve" | "," | toString latticeMatrix pol | ");" | newline;
        );
    );
    s | "X))()"
);

hasSerializableMapToMinimalK3Surface = (U,X) -> (
    f := cachedMapToMinimalK3Surface U;
    if f === null then return false;
    if instance(f,VirtualRationalMap) then (
        if not (U.cache#?"Normalization" and #(compositionFactors f) == 3) then return false;
        f = last compositionFactors f;
        if ring ambient source f =!= ambient source normalization(U,Verbose=>false) then return false;
    ) else if instance(f,WeightedRationalMap) then return false;
    if not instance(target f,EmbeddedProjectiveVariety) then return false;
    if f#"image" === null then return false;
    if (instance(X,CubicFourfold) or instance(X,GushelMukaiFourfold) or instance(X,VerraFourfold)) and (not isStandardK3surface f#"image") then return false;
    true
);

hasRationalSection = method(); -- used for DSCF and Verra fourfolds
