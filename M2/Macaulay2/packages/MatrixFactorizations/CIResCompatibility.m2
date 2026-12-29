--needsPackage "CompleteIntersectionResolutions"
--needsPackage "PushForward"

Matrix Array := Matrix => (M,L) -> ((M^[L_0])_[L_1])

higherHomotopyFactorization = method();
higherHomotopyFactorization(List,Complex) :=  (L,C) -> (
    Q := ring L_0;
    t := local t;
    S := Q[t_1..t_(length L)];
    f := sum(1..length L,i->L_(i-1)*t_i);
    C = C**S;
    H := makeHomotopies(matrix{{f}}, (C));
    Ln := apply(keys H,i->(i_1+2*(i_0)_0-1,i_1));
    Hn := new HashTable from for i from 0 to length Ln-1 list Ln_i => H#((keys H)#i);
    (lo,hi) := concentration C;
    Lo := select(toList(lo-1..hi+1),odd);
    Le := select(toList(lo-1..hi+1),even);
    T1 := table(Lo,Le,(u,v) ->
	if Hn#?(u,v) then map(C_u,C_v,Hn#(u,v)) else 0);
    T2 := table(Le,Lo,(u,v) ->
	if Hn#?(u,v) then map(C_u,C_v,Hn#(u,v)) else 0);
    Co := directSum apply(Lo,i->i => C_i);
    Ce := directSum apply(Le,i->i => C_i);
    M1 := map(Ce,Co,matrix T2);
    M2 := map(Co,Ce,matrix T1);
    ZZdfactorization {M1,M2}
    )

higherHomotopyFactorization(RingElement,Complex) := (f,C) -> (
    H := makeHomotopies(matrix{{f}}, (C));
    Ln := apply(keys H,i->(i_1+2*(i_0)_0-1,i_1));
    Hn := new HashTable from for i from 0 to length Ln-1 list Ln_i => H#((keys H)#i);
    (lo,hi) := concentration C;
    Lo := select(toList(lo-1..hi+1),odd);
    Le := select(toList(lo-1..hi+1),even);
    T1 := table(Lo,Le,(u,v) ->
	if Hn#?(u,v) then map(C_u,C_v,Hn#(u,v)) else 0);
    T2 := table(Le,Lo,(u,v) ->
	if Hn#?(u,v) then map(C_u,C_v,Hn#(u,v)) else 0);
    Co := directSum apply(Lo,i-> i => C_i);
    Ce := directSum apply(Le,i-> i => C_i);
    M1 := map(Ce,Co,matrix T2);
    M2 := map(Co,Ce,matrix T1);
    ZZdfactorization {M1,M2}
    )
    
--do higher homotopy factorization coming from a non-resolution
 --do example that contradicts the h(F**F) <= h(F) beta(F)  
    
toBranchedCover = method();
mfBranchedCover = (C,z) -> (
    Q := ring C;
    if any(flatten degrees (flattenRing Q)#0,i -> i != 0) then
        error "expected ambient variables of degree zero";
    d := period C;
    t := mfRootOfUnity C;
    f := potential C;
    S := Q[z];
    B := S/(S_0^d+sub(f,S));
    terms := apply(d,i -> C_i**B);
    blocks := table(d,d,(i,j) -> (
        x := if i == (j-1)%d then C.dd_j**B else map(terms#i,terms#j,0);
        if i == j then x + sub(t^i,B)*B_0*id_(terms#i) else x
        ));
    M := directSum terms;
    map(M,M,matrix blocks)
    )
toBranchedCover(ZZdFactorization,Symbol) := mfBranchedCover
toBranchedCover(ZZdFactorization,RingElement) := (C,z) -> mfBranchedCover(C,baseName z)

-- Flatten coefficient towers so that the degrees of their variables disappear too.
mfForgetGrading = R -> (
    if numgens R == 0 then return id_R;
    (A,p) := flattenRing R;
    S := newRing(A,Degrees=>toList(numgens A:0));
    phi := map(S,A,vars S,DegreeMap=>d -> degree 1_S) * p;
    if R.?rootOfUnity then S.rootOfUnity = phi promote(R.rootOfUnity,R);
    phi
    )
zeroOutDegrees = method();
zeroOutDegrees(Ring) := R -> target mfForgetGrading R
zeroOutDegrees(ZZdFactorization) := C -> (mfForgetGrading ring C) ** C

degreeSorter = method();
degreeSorter(ZZ,Module) := (d,M) -> (theDegs := degrees M;
    flatten for j to d-1 list positions(theDegs,i->(i_0%d == j))
    )

degreeSorter(ZZ,ZZ,Module) := (d,s,M) -> (theDegs := degrees M;
    flatten for j to d-1 list positions(theDegs,i->(i_0%d == (j+s)%d))
    )

degreeSorter(ZZ,Matrix) := (d,M) -> (L1 := degreeSorter(d,source M);
    L2 := degreeSorter(d,target M);
    (M_L1)^L2
    )

degreeSorter(ZZ,ZZ,Matrix) := (d,deg,M) -> (L1 := degreeSorter(d,source M);
    L2 := degreeSorter(d,deg,target M);
    (M_L1)^L2
    )
   

-- Multiplication by the branch variable is an endomorphism over the base.
-- Its d-th power is scalar on the presented module; taking its raw matrix
-- on a free cover can discard the relations that enforce this identity.
mfBranchedToFactorization = (M,Q) -> (
    R := ring M;
    if not instance(R,QuotientRing) or numgens ambient R != 1 or numcols presentation R != 1 then
        error "expected a branched cover with one branch variable and one relation";
    relation := (presentation R)_(0,0);
    powers := apply(exponents relation,e -> e#0);
    d := max powers;
    if d < 1 or any(powers,k -> k != 0 and k != d) or not isUnit leadCoefficient relation then
        error "expected a relation of the form z^d + f up to a unit";
    A := baseRing ambient R;
    phi := map(R,A);
    U := if instance(M,Matrix) then prune coker degreeSorter(d,-1,M) else M;
    T := pushFwd(phi,R_0*id_U);
    if not isFreeModule source T then (
        -- For a presentation from toBranchedCover, the original generators
        -- give a basis over A even when pushFwd returns redundant generators.
        b := pushforward(source T,map(U,,gens U));
        if isIsomorphism b then T = (T*b)//b;
        );
    if A =!= Q then T = map(Q,A) ** T;
    ZZdfactorization toList(d:T)
    )

branchedToMF = method();
branchedToMF(Module) := ZZdFactorization =>
branchedToMF(Matrix) := ZZdFactorization => M ->
    mfBranchedToFactorization(M,baseRing ambient ring M)
branchedToMF(Module,Ring) := ZZdFactorization =>
branchedToMF(Matrix,Ring) := ZZdFactorization => mfBranchedToFactorization

mooreMF = method();
mooreMF(ZZ) := p -> (
    if p < 0 or (p != 0 and not isPrime p) then error "expected zero or a prime characteristic";
    a := local a;
    x := local x;
    Q := if p==0 then QQ[a_0..a_2,x_0..x_2] else ZZ/p[a_0..a_2,x_0..x_2];
    M1 := matrix{{a_0*x_0,a_1*x_2,a_2*x_1},{a_1*x_1,a_2*x_0,a_0*x_2},{a_2*x_2,a_0*x_1,a_1*x_0}};
    M2 := matrix{{a_1*a_2*x_0^2-a_0^2*x_1*x_2,a_0*a_2*x_1^2-a_1^2*x_0*x_2,a_0*a_1*x_2^2-a_2^2*x_0*x_1},
	{a_0*a_2*x_2^2-a_1^2*x_0*x_1,a_0*a_1*x_0^2-a_2^2*x_1*x_2,a_1*a_2*x_1^2-a_0^2*x_0*x_2},
	{a_0*a_1*x_1^2-a_2^2*x_0*x_2,a_1*a_2*x_2^2-a_0^2*x_0*x_1,a_0*a_2*x_0^2-a_1^2*x_1*x_2}};
    ZZdfactorization {M1,M2}
    )


--constructs a rank 1, 2-generated maximal Cohen-Macaulay module based on
--input parameters specified by a list, and the integer d specifies the characteristic.
--if d is not specified the base field is chosen to be QQ
rk1MCM2gen = method()
rk1MCM2gen(List, ZZ) := ZZdFactorization =>  (L,d) -> (a := local a;
    b := local b;
    x := local x;
    if sort L =!= {2,3,4} then error "expected a permutation of {2,3,4}";
    if d < 0 or (d != 0 and not isPrime d) then error "expected zero or a prime characteristic";
    k := if d == 0 then QQ else ZZ/d;
    Q := k[x_1..x_4,a,b,Degrees=>{1,1,1,1,0,0}];
    an := (Q_*)_4;
    bn := (Q_*)_5;
    S := Q/(an^2-an+1,bn^2-bn+1);
    use S;
    (i,j,s) := toSequence L;
    M1 := matrix{{x_1-an*x_s,-(x_i^2+bn*x_i*x_j+bn^2*x_j^2)},{x_i-bn*x_j,x_1^2+an*x_1*x_s+an^2*x_s^2}};
    M2 := map(source M1,target M1,{{x_1^2+an*x_1*x_s+an^2*x_s^2,x_i^2+bn*x_i*x_j+bn^2*x_j^2},{-(x_i-bn*x_j),x_1-an*x_s}},Degree=>3);
    ZZdfactorization {M1,M2}
    )

rk1MCM2gen(List) := ZZdFactorization => L -> rk1MCM2gen(L, 0)

-*
--need to fix this code
rk1MCM3gen = method()
rk1MCM3gen(ZZ,ZZ) := ZZdFactorization => (p,type) -> (a := local a;
    b := local b;
    c := local c;
    d := local d;
    e := local e;
    x := local x;
    Q := if p==0 then QQ[x_1..x_4,a,b,c,d,e,Degrees => {1,1,1,1,0,0,0,0,0}] else ZZ/p[x_1..x_4,a,b,c,d,e, Degrees => {1,1,1,1,0,0,0,0,0}]; 
    an := (Q_*)_4;
    bn := (Q_*)_5;
    cn := (Q_*)_6;
    dn := (Q_*)_7;
    en := (Q_*)_8;
    S := Q/(an^2-an+1,bn^2-bn+1,cn^2-cn+1,dn^2-dn+1,en^2+en+1,bn*cn*dn-en*an);
    use S;
    M1 := local M1;
    M2 := local M2;
    if type==1 then (
	M1 = matrix{{0,x_1-an*x_4,x_2-bn*x_3},
	             {x_1-cn*x_2,-bn^2*x_3-an*bn*cn^2*en^2*x_4,bn^2*cn^2*x_3-an*bn*cn*en^2*x_4},
		     {x_3-dn*x_4,cn^2*x_2+bn*cn^2*x_3+an*cn*x_4,-x_1-cn*x_2-an*x_4}};
        M2 = transpose M1;
	return ZZdfactorization {M1,M2};
	);
    if type==2 then (
	M1 = matrix{{0,x_1+x_2,x_3-an*x_4},
	             {x_1+en*x_2,-x_3+cn*x_4,0},
		     {x_3-bn*x_4,0,-x_1-en^2*x_2}};
	M2 = matrix{{0,x_1+x_3,x_2-an*x_4},
	             {x_1-an^2*bn*x_3,-x_2+cn*x_4,0},
		     {x_2-bn*x_4,0,-x_1+an*bn^2*x_3}};
        return ZZdfactorization {M1,M2};
	);
    )


rk1MCM3gen(ZZ) := ZZdFactorization => type -> rk1MCM3gen(0, type)
*-


adjointFactorization = method()
adjointFactorization(Matrix) := ZZdFactorization => M -> (
    S := source M;
    T := target M;
    n := numcols M;
    if numrows M != n or not isFreeModule S or not isFreeModule T then
        error "expected a square matrix between free modules";
    -- The determinant degree follows from the shifts even when det M is zero.
    adj := if n == 0 then map(S,T,0,Degree=> -degree M) else (
        deg := (n-1)*degree M + sum(degrees S) - sum(degrees T);
        -- The exterior power gives all complementary minors in one engine
        -- call. Its dynamic strategy reuses polynomial subdeterminants, but
        -- the intermediate cache grows combinatorially on large dense inputs.
        strategy := if n <= 8 and numgens ring M > 0 and precision ring M == infinity
                    then Dynamic else null;
        minorsMatrix := exteriorPower(n-1,M,Strategy=>strategy);
        entries := table(n,n,(i,j) -> (-1)^(i+j)*minorsMatrix_(n-1-j,n-1-i));
        map(S,T,entries,Degree=>deg)
        );
    ZZdfactorization hashTable {1=>M,2=>adj}
    )









