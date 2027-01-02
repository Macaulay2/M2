------------------------------------------------------------------------
------------------------- Dual GM fourfolds ----------------------------
------------------------------------------------------------------------

dualLexPairs = sort subsets(toList(0..4),2);

dualLexPairsU = sort subsets(toList(0..3),2);

dualSkew = w -> matrix table(5,5,(i,j) -> if i == j then 0_(ring w) else (if i < j then 1 else -1) * w_(position(dualLexPairs,p -> p == sort {i,j}),0));

dualWedge = C -> matrix table(10,10,(i,j) -> det submatrix(C,dualLexPairs#i,dualLexPairs#j));

dualBracket = (z,a,b) -> sum(6,i -> z_(i,0) * (a_(dualLexPairsU#i#0,0) * b_(dualLexPairsU#i#1,0) - a_(dualLexPairsU#i#1,0) * b_(dualLexPairsU#i#0,0)));

dualStar = K -> sub(matrix {{0,0,0,0,0,1},{0,0,0,0,-1,0},{0,0,0,1,0,0},{0,0,1,0,0,0},{0,-1,0,0,0,0},{1,0,0,0,0,0}},K);

dualLeftInverse = A -> (
    n := numColumns A;
    if not (numRows A == n+1 and rank A == n) then error "internal error encountered: expected a matrix of maximal rank";
    j := position(flatten entries gens ker transpose A,x -> x != 0);
    (inverse(A | (id_((ring A)^(n+1)))_{j}))^{0..n-1}
);

dualEquations = (Q,J,R) -> (
    w := sub(J,R) * transpose vars R;
    a := (i,j) -> w_(position(dualLexPairs,p -> p == {i,j}),0);
    ideal apply(subsets(toList(0..4),4),l -> a(l_0,l_1) * a(l_2,l_3) - a(l_0,l_2) * a(l_1,l_3) + a(l_0,l_3) * a(l_1,l_2)) + ideal(transpose w * sub(Q,R) * w)
);

dualRationalRoots = f -> (
    if f == 0 or first degree f == 0 then return {};
    K := coefficientRing ring f;
    t := first gens ring f;
    apply(select(toList factor f,s -> degree first s == {1}),s -> - sub(sub(first s,t => 0),K) / sub(diff(t,first s),K))
);

dualFrame = c -> (
    pivot := position(flatten entries c,x -> x != 0);
    A := c | (id_((ring c)^5))_(delete(pivot,toList(0..4)));
    (A_{0..3}) | ((det A)^(-1) * A_{4})
);

dualConic = (Q,om,c) -> (
    C := dualFrame c;
    T := dualWedge C;
    o := transpose T * om;
    h := o^{0..3};
    if h == 0 then return;
    M := transpose T * Q * T;
    D := M^{0..3}_{0..3};
    E := gens ker transpose h;
    B := transpose E * D * E;
    if rank B != 2 then return;
    (C,T,M,o,h,D,E,B,E * gens ker B)
);

dualIsotropicDirections = data -> (
    (C,T,M,o,h,D,E,B,k) := data;
    ij := first select(sort subsets(toList(0..2),2),ij -> det submatrix(B,ij,ij) != 0);
    a := E_{first ij};
    b := E_{last ij};
    t := local t;
    P := (ring M)[t];
    r := sub(a,P) + P_0 * sub(b,P);
    L := apply(dualRationalRoots((transpose r * sub(D,P) * r)_(0,0)),u -> a + u * b);
    if transpose b * D * b == 0 then L = append(L,b);
    L
);

dualCandidateCenters = (Q,om) -> (
    K := ring Q;
    u := random(K^5,K^2);
    j := position(flatten entries u_{0},x -> x != 0);
    if j === null or rank u < 2 then return {};
    t := local t;
    P := K[t];
    T := (dualWedge((sub(u_{0},P) + P_0 * sub(u_{1},P)) | sub((id_(K^5))_(delete(j,toList(0..4))),P)))_{0..3};
    h := transpose T * sub(om,P);
    D := transpose T * sub(Q,P) * T;
    apply(dualRationalRoots det((D | h) || (transpose h | matrix{{0_P}})),s -> u_{0} + s * u_{1})
);

dualInputData = X -> (
    if not (dim ambient X == 8 and dim X == 4 and degree X == 10) then error "expected an ordinary Gushel-Mukai fourfold in PP^8";
    R := ring ambient X;
    K := coefficientRing R;
    if char K == 2 then error "expected a coefficient field of characteristic different from 2";
    j := toGrass X;
    G := target j;
    perm := apply(gens ring ambient G,u -> position(dualLexPairs,p -> p == toList last baseName u));
    if member(null,perm) then error "internal error encountered: unexpected Pluecker coordinates";
    lin := sub(matrix j,R);
    if not all(flatten entries lin,l -> l == 0 or degree l == {1}) then error "expected an ordinary Gushel-Mukai fourfold";
    J := (sub(transpose jacobian lin,K))^(apply(10,i -> position(perm,s -> s == i)));
    if rank J != 9 then error "expected an ordinary Gushel-Mukai fourfold";
    om := gens ker transpose J;
    if rank dualSkew om != 4 then error "expected an ordinary Gushel-Mukai fourfold";
    Ip := (map(R,ring ambient G,lin)) ideal G;
    q := select(flatten entries gens ideal X,l -> degree l == {2} and l % Ip != 0);
    if #q == 0 or Ip + ideal first q != ideal X then error "expected an ordinary Gushel-Mukai fourfold";
    left := dualLeftInverse J;
    (transpose left * ((2_K)^(-1) * sub(jacobian transpose jacobian matrix{{first q}},K)) * left,om,J,perm)
);

dualCenterAndDirection = (Q,om,lineMatrix) -> (
    local data; local dirs; local R; local r;
    if lineMatrix =!= null then (
        data = dualConic(Q,om,gens ker transpose((gens ker transpose dualSkew lineMatrix_{0}) | (gens ker transpose dualSkew lineMatrix_{1})));
        if data === null then error "the given line is not suitable: the lines through its vertex must form a conic of rank two";
        R = (inverse data_1) * lineMatrix;
        if R^{4..9} != 0 then error "internal error encountered: unexpected coordinates of the line";
        r = first select({R^{0..3}_{0},R^{0..3}_{1}},x -> rank(data_8 | x) == 2);
        if not (transpose data_4 * r == 0 and transpose r * data_5 * r == 0) then error "internal error encountered: the line is not on the fourfold";
        return (data,r);
    );
    if char ring Q == 0 then error "over fields of characteristic zero a line must be given";
    for i to 49 do for c in dualCandidateCenters(Q,om) do (
        data = dualConic(Q,om,c);
        if data =!= null then (
            dirs = dualIsotropicDirections data;
            if #dirs == 2 then return (data,first dirs);
        );
    );
    error "unable to find a suitable line on the fourfold; try again or give a line"
);

dualExchange = (M,o) -> (
    st := dualStar ring M;
    U := (gens ker transpose o) | (0 * o);
    Y := M * U + ((0 * U)_{0..8} | o);
    P := Y^{0..3} || (st * U^{4..9});
    Z := U^{0..3} || (- st * Y^{4..9});
    if rank P != 9 or transpose P * Z != transpose Z * P then error "internal error encountered: unable to compute the dual fourfold";
    H := gens ker transpose P;
    if rank dualSkew H != 4 then error "internal error encountered: the dual fourfold is not ordinary";
    ids := first select(subsets(toList(0..9),9),l -> rank(P_l) == 9);
    L := dualLeftInverse(P_ids);
    N := transpose L * transpose(P_ids) * Z_ids * L;
    if not (transpose P * N * P == transpose P * Z and transpose N == N) then error "internal error encountered: unable to compute the dual fourfold";
    (N,H,(Z_ids * L)^{0..3})
);

dualQuadraticMaps = (Q,om,J,R,lineMatrix) -> (
    (data,r) := dualCenterAndDirection(Q,om,lineMatrix);
    (C,T,M,o,h,D,E,B,k) := data;
    (N,H,Lu) := dualExchange(M,o);
    K := ring Q;
    st := dualStar K;
    J1 := gens ker transpose H;
    a := D * r;
    y := local y;
    A := K[y_0..y_8];
    w := sub(inverse(T) * J,R) * transpose vars R;
    z := w^{4..9};
    b := (sub(M,R) * w)^{0..3};
    e0 := dualBracket(z,a,h);
    F := sub(dualLeftInverse J1,R) * ((e0 * b - dualBracket(z,b,h) * sub(a,R) - dualBracket(z,a,b) * sub(h,R)) || (e0 * sub(st,R) * z));
    w1 := sub(J1,A) * transpose vars A;
    q := w1^{4..9};
    l := sub(Lu,A) * w1;
    e1 := dualBracket(q,r,k);
    G := sub(dualLeftInverse(J) * T,A) * ((e1 * l - dualBracket(q,l,k) * sub(r,A) - dualBracket(q,r,l) * sub(k,A)) || (e1 * sub(st,A) * q));
    (dualEquations(Q,J,R),dualEquations(N,J1,A),J1,F,G)
);

dualCheck = (I,I1,F,G) -> (
    pull := map(ring I,ring I1,transpose F);
    if (pull gens I1) % I != 0 then return false;
    back := pull G;
    back % I != 0 and (gens minors(2,(transpose vars ring I) | back)) % I == 0
);

dualRandomLine = X -> (
    (Q,om,J,perm) := dualInputData X;
    (data,r) := dualCenterAndDirection(Q,om,null);
    R := ring ambient X;
    pts := dualLeftInverse(J) * data_1 * ((data_8 | r) || map((ring Q)^6,(ring Q)^2,0));
    projectiveVariety ideal((vars R) * sub(gens ker transpose pts,R))
);

toDualFourfold = method(TypicalValue => RationalMap);
toDualFourfold (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := (X,L) -> (
    (Q,om,J,perm) := dualInputData X;
    R := ring ambient X;
    K := coefficientRing R;
    if not (ring ambient L === R and dim L == 1 and degree L == 1 and isSubset(L,X)) then error "expected a line contained in the fourfold";
    (I,I1,J1,F,G) := dualQuadraticMaps(Q,om,J,R,J * gens ker sub(transpose jacobian gens trim ideal L,K));
    if I != ideal X then error "internal error encountered: wrong equations of the fourfold";
    if not (dualCheck(I,I1,F,G) and dualCheck(I1,I,G,F)) then error "internal error encountered: the quadratic maps are not inverse to each other";
    Y := projectiveVariety(I1,MinimalGenerators=>true,Saturate=>false);
    G14 := GG(K,1,4);
    linY := (vars ring ambient Y) * sub(transpose(J1^perm),ring ambient Y);
    if ((map(ring ambient Y,ring ambient G14,linY)) gens ideal G14) % ideal Y != 0 then error "internal error encountered: wrong Pluecker embedding of the dual fourfold";
    Y.cache#"toGrass" = (Hom(Y,G14)) {linY};
    f := (Hom(X,Y)) {transpose F};
    forceInverseMap(f,(Hom(Y,X)) {transpose G});
    f
);
toDualFourfold EmbeddedProjectiveVariety := X -> toDualFourfold(X,dualRandomLine X);

------------------------------------------------------------------------
------------------ Lagrangian data and periods -------------------------
------------------------------------------------------------------------

LagrangianData = new Type of HashTable;

globalAssignment LagrangianData;

LagrangianData.synonym = "Lagrangian data";

lagrangianTriples = sort subsets(toList(0..5),3);

lagrangianSign = (K,l) -> (-1_K)^(#select(subsets(toList(0..#l-1),2),t -> l#(t#0) > l#(t#1)));

lagrangianFrame = K -> (
    J := matrix table(20,20,(i,j) -> (s := join(lagrangianTriples#i,lagrangianTriples#j); if #unique s == 6 then lagrangianSign(K,s) else 0_K));
    B := matrix table(20,10,(i,j) -> if lagrangianTriples#i == append(dualLexPairs#j,5) then 1_K else 0_K);
    (J,B,transpose J * B)
);

lagrangianData = method(TypicalValue => LagrangianData);
lagrangianData EmbeddedProjectiveVariety := X -> (
    k := if instance(X,GushelMukaiFourfold) then (surface X,"lagrangianData") else "lagrangianData";
    if X.cache#?k then return X.cache#k;
    (Q,om,J,perm) := dualInputData X;
    K := ring Q;
    (Jsym,B,C) := lagrangianFrame K;
    U := (gens ker transpose om) | map(K^10,K^1,0);
    A := B * U + C * (- Q * U + om * (id_(K^10))^{9});
    if not (rank A == 10 and transpose A * Jsym * A == 0) then error "internal error encountered: the computed subspace is not Lagrangian";
    X.cache#k = new LagrangianData from {"fourfold" => X, "matrix" => A, "equations" => (Q,om,J,U)}
);

matrix LagrangianData := o -> L -> L#"matrix";

toString LagrangianData := net LagrangianData := L -> if hasAttribute(L,ReverseDictionary) then toString getAttribute(L,ReverseDictionary) else "Lagrangian data (V_6,V_5,A)";
texMath LagrangianData := texMath @@ net;

lagrangianDataDescription = (L,useTeX) -> (
    X := L#"fourfold";
    if instance(X,HodgeSpecialFourfold) then return (if useTeX then shortDescriptionFourfoldTeX X else shortDescriptionFourfold X);
    if hasAttribute(X,ReverseDictionary) then return (if useTeX then shortTeX texMath getAttribute(X,ReverseDictionary) else toString getAttribute(X,ReverseDictionary));
    if useTeX then shortTeX "\\text{a Gushel-Mukai fourfold}" else "a Gushel-Mukai fourfold"
);

LagrangianData#{Standard,AfterPrint} = LagrangianData#{Standard,AfterNoPrint} = L -> (
    << endl << concatenate(interpreterDepth:"o") << lineNumber << " : " << "Lagrangian data of " << lagrangianDataDescription(L,false) << endl;
);
LagrangianData#{WebApp,AfterPrint} = LagrangianData#{WebApp,AfterNoPrint} = L -> customWebAppAfterPrint("Lagrangian data of ",lagrangianDataDescription(L,true));

parameterCount LagrangianData := o -> L -> (
    X := L#"fourfold";
    if not instance(X,GushelMukaiFourfold) then error "expected the Lagrangian data of a GM fourfold containing a surface";
    S := surface X;
    if (not o.Verbose) and X.cache#?(S,"periodParameterCount") then return X.cache#(S,"periodParameterCount");
    Y := ambientFivefold X;
    pc := parameterCount(X,Verbose=>o.Verbose);
    w := first pc;
    N := normalSheaf(S,Y);
    Z := ambientVariety S;
    I := idealOfSubvariety makeSubvariety(S,Y);
    makeSubvariety(S,Z);
    b := basis(0,module N);
    (Q,om,J,U) := L#"equations";
    K := ring Q;
    R := ring ambient X;
    q := first select(flatten entries gens ideal X,l -> degree l == {2} and sub(l,ring Y) != 0);
    c := sub(matrix{{sub(q,ring Y)}} // gens I,ring variety N);
    nu := apply(numcols b,i -> lift(((matrix homomorphism b_{i}) * c)_(0,0),R));
    left := dualLeftInverse J;
    (Jsym,B,C) := lagrangianFrame K;
    A := matrix L;
    sp := flatten apply(10,i -> apply(toList(i..9),j -> (i,j)));
    tangent := D -> (H := transpose A * Jsym * D; if H != transpose H then error "internal error encountered: expected a symmetric form"; transpose matrix{apply(sp,ij -> H_ij)});
    joinCols := V -> fold((u,v) -> u | v,map(K^55,K^0,0),V);
    forms := F -> joinCols apply(F,f -> tangent(C * (- transpose left * ((2_K)^(-1) * sub(jacobian transpose jacobian matrix{{f}},K)) * left * U)));
    act := (i,j) -> matrix table(20,20,(s,t) -> (tr := lagrangianTriples#t; if not member(j,tr) or (i != j and member(i,tr)) then 0_K else (y := apply(tr,u -> if u == j then i else u); if sort y == lagrangianTriples#s then lagrangianSign(K,y) else 0_K)));
    orb := joinCols flatten apply(6,i -> apply(6,j -> tangent(act(i,j) * A)));
    if rank orb != 35 then error "internal error encountered: unexpected dimension of the orbit of the Lagrangian subspace";
    if rank(orb | forms flatten entries basis(2,R)) != 55 then error "internal error encountered: the GM fourfolds in the fivefold do not fill the period domain";
    F := forms(flatten entries super basis(2,ideal S) | nu);
    n := rank F;
    if n != 45 - w then error "unable to compute all first-order deformations of the surface";
    r := rank(orb | F);
    if o.Verbose then (
        << "-- A: Lagrangian subspace of wedge^3 V_6 associated with X, where V_6 = V_5 + K and G(1,4) = G(2,V_5)" << endl;
        << "-- tangent space to LGr(10,wedge^3 V_6) at A: Sym^2 A^*, of dimension 55" << endl;
        << "-- tangent space to the orbit of A under PGL(V_6): dimension 35" << endl;
        << "-- quadrics Q' with Q'|_S = -nu(Q) for some nu in H^0(N_{S,Y}), where Q is the quadric of X: " << n << " = 45 - " << w << endl;
        << "--   (first-order deformations of X in Y containing a deformation of S, with the hyperplane fixed;" << endl;
        << "--   the derivative of A in the direction Q' is the symmetric form induced by Q' on A)" << endl;
        << "-- rank of these forms together with the tangent space to the orbit: " << r << endl;
        << "-- dim (image in the period domain) >= " << r << " - 35 = " << r-35 << endl;
        << "-- codim (image in the period domain) <= 20 - " << r-35 << " = " << 55-r << endl;
        if w == 1 or last last pc == 0 then << "-- dim (fibres of the period map restricted to the family) <= (24 - " << w << ") - (" << r << " - 35) = " << 59-w-r << endl;
    );
    if X.cache#?(S,"periodParameterCount") and X.cache#(S,"periodParameterCount") =!= (55-r,(n,r)) then error "internal error encountered in parameterCount: cached and computed values differ";
    X.cache#(S,"periodParameterCount") = (55-r,(n,r))
);
