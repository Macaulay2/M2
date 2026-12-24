
------------------------------------------------------------------------
--------- Lattice-polarized K3 surfaces from fourfolds -----------------
------------------------------------------------------------------------

LatticePolarizedK3SurfaceFromFourfold = new Type of MutableHashTable;
globalAssignment LatticePolarizedK3SurfaceFromFourfold;
LatticePolarizedK3SurfaceFromFourfold.synonym = "K3 surface";

describe LatticePolarizedK3SurfaceFromFourfold := S -> (
    U := underlyingK3 S;
    D := describe U;
    netOut := net D;
    texOut := replace(///\\end\{aligned\}\z///,"",texMath D);
    sanityCheckDSCF S;
    if S#"LatticePolarization" === null then return netTexMath(
        netOut || "Lattice polarization: not yet computed; rerun 'polarizedK3surface'",
        texOut | newline | "\\\\&\\text{Lattice polarization: not yet computed; rerun }\\texttt{polarizedK3surface}\\end{aligned}"
    );
    M := latticeMatrix S;
    isDetAsExpected := () -> (
        D := expectedLatticeDiscriminant recoverFourfold S;
        instance(D,ZZ) and D + (det M) == 0
    );
    if isVirtualLatticeK3 S and computationStatus S <= 3 then (
        netOut = netOut || ("Lattice intersection matrix (virtual, computed from U): " | (net M) | net(if isDetAsExpected() then " (det = " | (toString det M) | ") ✓" else ""));
        texOut = texOut | newline | "\\\\&\\text{Lattice intersection matrix (virtual, computed from }U\\text{): }" | (texMath M) | (if isDetAsExpected() then "\\text{ (det = }" | (texMath det M) | "\\text{) }\\checkmark" else "");
    );
    if computationStatus S >= 4 and isDetAsExpected() then (
        netOut = netOut || "[ use oo(a,b) or oo(g) for polarized K3 models ]";
        netOut = netOut || "[ call latticePolarization(oo) for the lattice polarization ]";
        texOut = texOut | newline | "\\\\&[\\text{use }\\texttt{oo(a,b)}\\text{ or }\\texttt{oo(g)}\\text{ for polarized K3 models}]";
        texOut = texOut | newline | "\\\\&[\\text{call }\\texttt{latticePolarization(oo)}\\text{ for the lattice polarization}]";
    );
    netTexMath(netOut,texOut | "\\end{aligned}")
);

net LatticePolarizedK3SurfaceFromFourfold := S -> net describe S;
texMath LatticePolarizedK3SurfaceFromFourfold := S -> texMath describe S;

LatticePolarizedK3SurfaceFromFourfold#{Standard,AfterPrint} =
LatticePolarizedK3SurfaceFromFourfold#{Standard,AfterNoPrint} = S -> (
    sanityCheckDSCF S;
    << endl << concatenate(interpreterDepth:"o") << lineNumber << " : " << "Lattice-polarized K3 surface associated to " << (shortDescriptionFourfold recoverFourfold S) << " — " << computationStatusLog(S) << endl;
);

LatticePolarizedK3SurfaceFromFourfold#{WebApp,AfterPrint} =
LatticePolarizedK3SurfaceFromFourfold#{WebApp,AfterNoPrint} = S -> (
    sanityCheckDSCF S;
    customWebAppAfterPrint("Lattice-polarized K3 surface associated to ", shortDescriptionFourfoldTeX recoverFourfold S, " — ", computationStatusLog(S));
);

underlyingK3 = method();
underlyingK3 LatticePolarizedK3SurfaceFromFourfold := S -> S#"UnderlyingK3";
projectiveVariety LatticePolarizedK3SurfaceFromFourfold := o -> S -> (
    if dim underlyingK3 S == -1 then << "-- warning: underlying K3 surface not fully computed" << endl;
    underlyingK3 S
);
surface LatticePolarizedK3SurfaceFromFourfold := S -> projectiveVariety S;

coefficientRing LatticePolarizedK3SurfaceFromFourfold := S -> coefficientRing underlyingK3 S;
genus LatticePolarizedK3SurfaceFromFourfold := S -> (
    Y := underlyingK3 S;
    if instance(Y,WeightedProjectiveVariety) and degrees ring ambient Y === {{1},{1},{1},{3}} and dim Y == 2 and codim Y == 1 and degree Y == 6 then return 2;
    if dim Y == -1 then error "unable to determine genus: underlying K3 surface not fully computed";
    sectionalGenus Y
);
degree LatticePolarizedK3SurfaceFromFourfold := S -> 2*(genus S)-2;
building LatticePolarizedK3SurfaceFromFourfold := S -> building underlyingK3 S;
recoverFourfold LatticePolarizedK3SurfaceFromFourfold := S -> recoverFourfold underlyingK3 S;
map(LatticePolarizedK3SurfaceFromFourfold,ZZ,ZZ) := o -> (S,a,b) -> map(latticePolarization S,a,b);

getInverseFanoMap LatticePolarizedK3SurfaceFromFourfold := S -> getInverseFanoMap underlyingK3 S;
mapFromWtoP2xP2 LatticePolarizedK3SurfaceFromFourfold := o -> S -> mapFromWtoP2xP2(underlyingK3 S,Verbose=>o.Verbose);
mapFromUtoP2xP2 LatticePolarizedK3SurfaceFromFourfold := o -> S -> mapFromUtoP2xP2(underlyingK3 S,Verbose=>o.Verbose);

latticePolarization = method();
latticePolarization LatticePolarizedK3SurfaceFromFourfold := S -> (
    if S#"LatticePolarization" === null then error "lattice polarization not computed; rerun polarizedK3surface";
    S#"LatticePolarization"
);

latticeMatrix LatticePolarizedK3SurfaceFromFourfold := S -> latticeMatrix latticePolarization S;

isVirtualLatticeK3 = method();
isVirtualLatticeK3 LatticePolarizedK3SurfaceFromFourfold := S -> S#"LatticePolarization" =!= null and (S#"LatticePolarization")#"isVirtual";

parsePolarizedK3surfaceOptions = (X,o) -> (
    if not instance(o.Verbose,Boolean) then error "expected a Boolean value for option 'Verbose'";
    local StrK3; local StrPol;
    StrK3Set := {"Inverse","Approximate"};
    StrPolSet := {null, "Genus2Curve", "Genus2Curve-Virtual", "SpecialCurve", "SpecialCurve-Virtual"};
    if instance(X,DoublySpecialCubicFourfold) then StrPolSet = StrPolSet | {"MapFromW", "MapFromW-Virtual", "MapFromU", "MapFromU-Virtual"};
    if member(o.Strategy,StrPolSet)
    then (StrK3,StrPol) = (null,o.Strategy)
    else if member(o.Strategy,StrK3Set)
    then (StrK3,StrPol) = (o.Strategy,null)
    else if instance(o.Strategy,VisibleList) and # o.Strategy == 2 and member(first o.Strategy, StrK3Set) and member(last o.Strategy, StrPolSet)
    then (StrK3,StrPol) = toSequence o.Strategy
    else error("polarizedK3surface: invalid Strategy; expected one of " | (toString apply(select(StrPolSet, s -> s =!= null), s -> "\"" | s | "\"")) | ", or " | (toString apply(StrK3Set, s -> "\"" | s | "\"")) | ", or a pair of these");
    if instance(X,VerraFourfold) and o.FanoMapType =!= null then error "polarizedK3surface: option FanoMapType is not available for Verra fourfolds";
    if not member(o.FanoMapType,{null,"Standard","P2xP2"}) then error("polarizedK3surface: invalid FanoMapType '" | toString(o.FanoMapType) | "'; expected one of {\"Standard\", \"P2xP2\"}");
    (StrK3,StrPol)
);

polarizedK3surface = method(TypicalValue => LatticePolarizedK3SurfaceFromFourfold, Options => {Verbose => false, Strategy => null, FanoMapType => null});
polarizedK3surface DoublySpecialCubicFourfold := o -> X -> (
    (StrK3,StrPol) := parsePolarizedK3surfaceOptions(X,o);
    local E;
    mu := getCachedFanoMapIfCompatible(X,o.FanoMapType);
    if mu === null or (not mu.cache#?("LatticePolarizedK3SurfaceFromFourfold",X)) then (
        U := associatedUnderlyingK3Raw(X, Verbose=>o.Verbose, Strategy=>StrK3, FanoMapType=>o.FanoMapType);
        assert(mu === null or mu === first building U);
        mu = first building U;
        if mu.cache#?("LatticePolarizedK3SurfaceFromFourfold",X) then (
            E = mu.cache#("LatticePolarizedK3SurfaceFromFourfold",X);
        ) else (
            E = new LatticePolarizedK3SurfaceFromFourfold from {
                symbol cache => new CacheTable,
                "UnderlyingK3" => U,
                "LatticePolarization" => null
            };
            mu.cache#("LatticePolarizedK3SurfaceFromFourfold",X) = E;
        );
        E.cache#"userStrategyPolarization" = StrPol;
        return E;
    );
    E = mu.cache#("LatticePolarizedK3SurfaceFromFourfold",X);
    if StrPol === null then (
        if E#"LatticePolarization" =!= null then return E;
        if E.cache#?"userStrategyPolarization" then StrPol = E.cache#"userStrategyPolarization";
    );
    StrPol = setStrategyForPolarization(E,StrPol);
    if not E.cache#?("polarization",StrPol) then E.cache#("polarization",StrPol) = associatedLatticePolarizationRaw(underlyingK3 E,Verbose=>o.Verbose,Strategy=>StrPol);
    T := E.cache#("polarization",StrPol);
    E#"UnderlyingK3" = T#"UnderlyingSurface";
    E#"LatticePolarization" = T;
    E
);

polarizedK3surface LatticePolarizedK3SurfaceFromFourfold := o -> S -> polarizedK3surface(recoverFourfold S,Verbose=>o.Verbose,Strategy=>o.Strategy,FanoMapType=>o.FanoMapType);

polarizedK3surface VerraFourfold := o -> X -> (
    (StrK3,StrPol) := parsePolarizedK3surfaceOptions(X,o);
    local E;
    S := surface X;
    if not X.cache#?(S,"polarizedK3surface") then (
        E = new LatticePolarizedK3SurfaceFromFourfold from {
            symbol cache => new CacheTable,
            "UnderlyingK3" => associatedK3surface(X,Verbose=>o.Verbose,Strategy=>StrK3),
            "LatticePolarization" => null
        };
        E.cache#"userStrategyPolarization" = StrPol;
        return X.cache#(S,"polarizedK3surface") = E;
    );
    E = X.cache#(S,"polarizedK3surface");
    if StrPol === null then (
        if E#"LatticePolarization" =!= null then return E;
        if E.cache#?"userStrategyPolarization" then StrPol = E.cache#"userStrategyPolarization";
    );
    StrPol = setStrategyForPolarization(E,StrPol);
    if not E.cache#?("polarization",StrPol) then E.cache#("polarization",StrPol) = associatedLatticePolarizationRaw(underlyingK3 E,Verbose=>o.Verbose,Strategy=>StrPol);
    T := E.cache#("polarization",StrPol);
    if det latticeMatrix T != - discriminant X then << "-- warning: det of the lattice on the K3 surface (" << det latticeMatrix T << ") differs from the discriminant of the fourfold (" << discriminant X << ")" << endl;
    E#"UnderlyingK3" = T#"UnderlyingSurface";
    E#"LatticePolarization" = T;
    E
);

restoreLatticePolarization = X -> (
    k := if instance(X,VerraFourfold) then (surface X,"LatticePolarizationData") else if instance(X,DoublySpecialCubicFourfold) then append(surfaces X,"LatticePolarizationData") else return;
    if not (X.cache#?k and computationStatus X == 2) then return;
    (C,M) := X.cache#k;
    E := polarizedK3surface X;
    Utilde := underlyingK3 E;
    if not (ring ambient C === ring ambient Utilde and isSubset(C,Utilde)) then return;
    E#"LatticePolarization" = new LatticePolarizationOnK3Surface from {
        symbol cache => new CacheTable,
        "Fourfold" => X,
        "UnderlyingSurface" => Utilde,
        "specialCurve" => C,
        "latticeMatrix" => M,
        "isVirtual" => false
    };
);

polarizedK3surface SurfaceAssociatedToRationalFourfold := o -> S -> (
    X := recoverFourfold S;
    if not (instance(X,DoublySpecialCubicFourfold) or instance(X,VerraFourfold)) then error "K3 surface is expected to be associated to a doubly special cubic fourfold or to a Verra fourfold";
    polarizedK3surface(X,Verbose=>o.Verbose,Strategy=>o.Strategy,FanoMapType=>o.FanoMapType)
);

polarize LatticePolarizedK3SurfaceFromFourfold := o -> S -> polarizedK3surface(S,Verbose=>false);

associatedK3surface DoublySpecialCubicFourfold := o -> X -> polarizedK3surface(X,Verbose=>o.Verbose,Strategy=>o.Strategy);

------------------------------------------------------------------------
------------------------------------------------------------------------

EmbeddedLatticePolarizedK3SurfaceFromFourfold = new Type of LatticePolarizedK3SurfaceFromFourfold;
globalAssignment EmbeddedLatticePolarizedK3SurfaceFromFourfold;
EmbeddedLatticePolarizedK3SurfaceFromFourfold.synonym = "K3 surface";

embeddedLatticePolarizedK3SurfaceFromFourfold = method(TypicalValue => EmbeddedLatticePolarizedK3SurfaceFromFourfold);
embeddedLatticePolarizedK3SurfaceFromFourfold (LatticePolarizedK3SurfaceFromFourfold,RationalMap,MultiprojectiveVariety,Matrix) := (E,h,D,A) -> (
    assert(dim D == 1 and dim image h == 2 and isSubset(D,image h));
    L := new LatticePolarizationOnK3Surface from {
        symbol cache => new CacheTable,
        "Fourfold" => recoverFourfold E,
        "UnderlyingSurface" => image h,
        "specialCurve" => D,
        "latticeMatrix" => A,
        "isVirtual" => false
    };
    new EmbeddedLatticePolarizedK3SurfaceFromFourfold from {
        symbol cache => new CacheTable,
        "ParentK3Surface" => if E#?"ParentK3Surface" then E#"ParentK3Surface" else E,
        "MapFromParentK3Surface" => if E#?"MapFromParentK3Surface" then append(E#"MapFromParentK3Surface",h) else {h},
        "UnderlyingK3" => image h,
        "LatticePolarization" => L
    }
);

describe EmbeddedLatticePolarizedK3SurfaceFromFourfold := E -> (
    X := recoverFourfold E;
    B := latticeMatrix E;
    g := genus E;
    A := matrix 0; d := 0;
    if instance(X,DoublySpecialCubicFourfold) then (
        A = latticeIntersectionMatrix3x3 X;
        d = det A;
    ) else if instance(X,VerraFourfold) then (
        d = discriminant X;
        A = X.cache#(surface X,"LatticeIntersectionMatrix");
    );
    netOut := "Lattice-polarized K3 surface of genus " | (toString g) | " in " | (net ambient underlyingK3 E);
    netOut = netOut || (("of lattice discriminant det(") | (net B) | ") = " | (toString det B));
    if instance(X,DoublySpecialCubicFourfold) then (
        netOut = netOut || ("associated to a " | shortDescriptionFourfold(X,false) | " of lattice discriminant");
        netOut = netOut || ((net(newline | "det(")) | (net A) | (net(newline | ") = " | (toString d))));
    ) else if instance(X,VerraFourfold) then (
        netOut = netOut || "associated to a Verra fourfold of lattice discriminant";
        netOut = netOut || ((net "-det(") | (net A) | net(") = " | (toString d)));
    );
    texOut := "\\begin{aligned}&\\text{Lattice-polarized K3 surface of genus }" | (texMath g) | "\\text{ in }" | (texMath ambient underlyingK3 E);
    texOut = texOut | newline | "\\\\&\\text{of lattice discriminant }\\det" | (texMath B) | " = " | (texMath det B);
    if instance(X,DoublySpecialCubicFourfold) then (
        texOut = texOut | newline | "\\\\&\\text{associated to a }" | (texMath shortDescriptionFourfoldTeX(X,false)) | "\\text{ of lattice discriminant}";
        texOut = texOut | newline | "\\\\&\\det" | (texMath A) | " = " | (texMath det A);
    ) else if instance(X,VerraFourfold) then (
        texOut = texOut | newline | "\\\\&\\text{associated to a Verra fourfold of lattice discriminant}";
        texOut = texOut | newline | "\\\\&-\\det" | (texMath A) | " = " | (texMath d);
    );
    netTexMath(netOut,texOut | "\\end{aligned}")
);

net EmbeddedLatticePolarizedK3SurfaceFromFourfold := E -> net describe E;
texMath EmbeddedLatticePolarizedK3SurfaceFromFourfold := E -> texMath describe E;

EmbeddedLatticePolarizedK3SurfaceFromFourfold#{Standard,AfterPrint} =
EmbeddedLatticePolarizedK3SurfaceFromFourfold#{Standard,AfterNoPrint} = E -> (
    << endl << concatenate(interpreterDepth:"o") << lineNumber << " : " << "Lattice-polarized K3 surface associated to " << (shortDescriptionFourfold recoverFourfold E) << endl;
);

EmbeddedLatticePolarizedK3SurfaceFromFourfold#{WebApp,AfterPrint} =
EmbeddedLatticePolarizedK3SurfaceFromFourfold#{WebApp,AfterNoPrint} = E -> (
    customWebAppAfterPrint("Lattice-polarized K3 surface associated to ", shortDescriptionFourfoldTeX recoverFourfold E);
);

building EmbeddedLatticePolarizedK3SurfaceFromFourfold := E -> (
    (mu,U,LC,f) := building E#"ParentK3Surface";
    (mu,U,LC,virtualCompose prepend(f,E#"MapFromParentK3Surface"))
);
recoverFourfold EmbeddedLatticePolarizedK3SurfaceFromFourfold := E -> recoverFourfold E#"ParentK3Surface";

LatticePolarizedK3SurfaceFromFourfold Sequence := (E,ab) -> (
    Verb := false;
    if #ab >= 2 and #ab <= 3 and instance(last ab,Option) then (
        opt := toSequence last ab;
        if first opt =!= Verbose then error "Verbose is the only available option";
        Verb = last opt;
        if not instance(Verb,Boolean) then error "expected a Boolean value";
        ab = drop(ab,-1);
    );
    L := latticePolarization E;
    M := latticeMatrix L;
    if #ab == 1 and instance(first ab,ZZ) then (
        ab = first ab;
        if ab < 2 then error "expected genus at least 2";
        scPol := scanPolarizations(3,M);
        scPol = select(scPol, v -> v_0 == ab and v_5 == det M);
        if #scPol == 0 then error("failed to find a valid divisor D = aH+bC on K3 surface with D^2 = "|toString(2*ab-2)|"; try polarize(i,...) manually");
        ab = ((first scPol)_3,(first scPol)_4);
    );
    if not(#ab == 2 and instance(first ab,ZZ) and instance(last ab,ZZ)) then error "expected an integer or a sequence of two integers";
    (a,b) := ab;
    if E.cache#?("EmbeddedByLatticePolarization",a,b) then return E.cache#("EmbeddedByLatticePolarization",a,b);
    -- if gcd(a,b) != 1 then error "expected a and b to be coprime for a primitive polarization";
    g := lift((a^2*M_(0,0) + 2*a*b*M_(0,1) + b^2*M_(1,1) + 2)/2, ZZ);
    if g < 2 then error "invalid pair of integers: map target would have dimension < 2";
    K := coefficientRing E;
    P := if g == 2 then PP_K(1,1,1,3) else PP_K^g;
    if Verb then << "-- (▪) constructing K3 surface of genus " << g << " in " << (net P) << endl;
    if isVirtualLatticeK3 E then (
        if Verb then << "  -- using divisor D = aH+bC, with D^2=" << 2*g-2 << "=2*" << g << "-2, where (a,b) = " << toString(a,b) << endl;
        d1 := if g == 2 then a*M_(0,0) + b*M_(0,1) else a*M_(0,1) + b*M_(1,1);
        n1 := if g == 2 then M_(0,0) else M_(1,1);
        if d1 < 1 then error "failed to construct (virtual) lattice-polarized K3 surface";
        << "-- warning: lattice polarization is virtual; rerun polarizedK3surface with an appropriate option, e.g. Strategy=>\"SpecialCurve\"" << endl;
        << "-- no polarized K3 surface constructed; returning a virtual lattice polarization only" << endl;
        return latticePolarizationOnK3Surface(underlyingK3 E, 2*g-2, d1, n1);
    );
    if Verb then (
        << "  -- from K3 surface of genus " << (genus E) << " in " << (net ambient underlyingK3 E) << endl;
        << "  -- using divisor D = aH+bC, with D^2=" << 2*g-2 << "=2*" << g << "-2, where (a,b) = " << toString(a,b) << endl;
    );
    h := mapDefinedByLatticePolarization(L,P,a,b,Verbose=>Verb,Verify=>true);
    if Verb then << "-- (▪) constructing polarization on K3 surface of genus " << g << " in " << (net P) << "..." << endl;
    Y := source h;
    T := image h;
    local D; local A;
    if g == 2 then (
        D = h (Y * random(1,0_Y));
        H := T * random(1,0_T);
        if dim D != 1 or dim H != 1 then error "failed to obtain divisor curve for polarization";
        D' := h (Y * random(1,0_Y));
        H' := T * random(1,0_T);
        if dim(H*H') != 0 or dim(H*D) != 0 or dim(D*D') != 0 then error "expected the intersection of divisors on the surface to be zero-dimensional";
        v00 := degree(H*H'); -- since the dimension is zero, this equals 'degree image segreEmbedding(..)' (pkg: MultiprojectiveVarieties)
        v01 := degree(H*D);
        v11 := degree(D*D');
        A = matrix {{v00,v01},{v01,v11}};
        if v00 != 2 or v11 != M_(0,0) then error("unexpected lattice matrix on the genus 2 K3 surface: "|(toString A));
        if v01 != a*M_(0,0) + b*M_(0,1) then error("failed to obtain polarization: divisor curves have intersection number "|(toString v01)|", expected "|toString(a*M_(0,0) + b*M_(0,1)));
    ) else (
        D = h L#"specialCurve";
        if dim D == -1 then (
            if Verb then << "  -- need to move curve divisor on K3 surface" << endl;
            Q := L#"specialCurve";
            gQ := sectionalGenus Q;
            if gQ == 0 then error "cannot move rational curve divisor on K3 surface";
            mQ := mapDefinedByLatticePolarization(L,gQ,0,1,Verbose=>Verb,Verify=>true);
            Q' := mQ^* random(1,0_(target mQ));
            if dim Q' == 1 and degree Q' == degree Q and sectionalGenus Q' == gQ and dim(Q*Q') == 0 and degree(Q*Q') == 2*gQ-2 then (
                D = h Q';
            ) else (
                if Verb then << "  -- failed to move curve divisor" << endl;
            );
        );
        if dim D != 1 then error "failed to obtain divisor curve for polarization";
        if degree D != a*M_(0,1) + b*M_(1,1) then error("failed to obtain polarization: divisor curve has degree "|(toString degree D)|", expected "|toString(a*M_(0,1) + b*M_(1,1)));
        A = matrix {{2*g-2, degree D}, {degree D, M_(1,1)}};
    );
    if Verb then (
        if det A != det M then (
            << "-- unsuitable lattice discriminant on the genus " << g << " K3 surface: " << det A << " != " << det M << endl;
        ) else (
            << "-- (✓) polarized K3 surface of genus " << g << " in " << (net P) << " successfully constructed" << endl;
        );
    );
    E.cache#("EmbeddedByLatticePolarization",a,b) = embeddedLatticePolarizedK3SurfaceFromFourfold(E,h,D,A)
);

LatticePolarizedK3SurfaceFromFourfold ZZ := (E,g) -> E(g,Verbose=>false);
