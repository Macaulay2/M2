newPackage(
	"IncidenceCorrespondenceCohomology",
    	Version => "0.3", 
    	Date => "November 20, 2026",
    	Authors => {
	    {Name => "Annet Kyomuhangi", 
		  Email => "annet.kyomuhangi@gmail.com", 
	HomePage=>"https://people.busitema.ac.ug/staff/academic-staff/annet-kyomuhangi"}, 
	    {Name => "Emanuela Marangone", 
		  Email => "emanuela.marangone@edu.unige.it", 
		  HomePage => "https://emanuelamarangone.wixsite.com/marangone"}, 
	    {Name => "Claudiu Raicu", 
		  Email => "craicu@nd.edu", 
		  HomePage => "https://www3.nd.edu/~craicu/"}, 
	    {Name => "Ethan Reed",
		  Email => "ethan.reed@amss.ac.cn", 
		  HomePage => "https://sites.google.com/view/ethan-reed/home"}
	    },
    	Headline => "Cohomology on the incidence correspondence, bundles of principal parts, and Lefschetz properties",
	Keywords => {"Algebraic Geometry", "Commutative Algebra", "Flag Varieties"},
	PackageImports => {"BoijSoederberg"}
	--Certification => {
	  --   "journal name" => "",
	    -- "journal URI" => "",
	     --"article title" => "",
	    -- "acceptance date" => "",
	    -- "published article URI" => "",
	    -- "published article DOI" => "",
	    -- "published code URI" => "",
	    -- "repository code URI" => "",
	    -- "release at publication" => "",	    
	    -- "version at publication" => "",
	    -- "volume number" => "",
	    -- "volume URI" => ""
	     --}
    	)
    
    


export {--options
"FindCharacter",
"Multidegree",
"GorensteinAlg",
"MonomialAlg",
"HmMethods",
--methods and functions
"splittingFdr",
"splittingPrincipalParts",
"hanMonsky",
"hasWLP",
"monomialCIsWithoutWLP",
"hasSLP",
"recursiveDividedCohomology",
"nimDividedCohomology", 
"incidenceCohomology",
"verlindeCohomology",
"cohomologyTableDividedPowers"}


---------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------------------------------------------------
-- Common input checks
---------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------------------------------------------------


--Check for characteristic, the input p must be a prime or zero.
checkCharacteristic = p -> (
    if not instance(p,ZZ) then error "expected an integer characteristic";
    if p != 0 and not isPrime p then error "expected p = 0 or a prime";
    )

--Used in "hanMonsky", "hasWLP" and "hasSLP"
checkExponents = L -> (
    if not all(L, a -> instance(a,ZZ)) then error "expected integer exponents";
    if any(L, a -> a < 1) then error "expected positive exponents";
    )

--Used in "verlindeCohomology" and "cohomologyTableDividedPowers"
checkAmbient = R -> (
    if instance(R,ZZ) then (
        if R < 2 then error "expected n >= 2";
        )
    else (
        if not instance(R,PolynomialRing) then error "expected n or a polynomial character ring";
        if coefficientRing R =!= ZZ then error "expected a character ring over ZZ";
        if numgens R < 2 then error "expected at least two character variables";
        );
    )

--Used in "incidenceCohomology"
checkLaurent = R -> (
    if not instance(R,ZZ) then
        if any(gens R, z -> not isUnit z) then
            error "expected a Laurent character ring; use Inverses => true, MonomialOrder => Lex";
    )

--Used in "recursiveDividedCohomology","nimDividedCohomology" and "incidenceCohomology"
checkCohomologyData = (L,R,divided) -> (
    if not all(take(L,4), a -> instance(a,ZZ)) then error "expected integer cohomology parameters";
    checkCharacteristic(L#1);
    if divided and L#2 < 0 then error "expected divided power d >= 0";
    checkAmbient R;
    )

--Used in "recursiveDividedCohomology" and "incidenceCohomology"
checkExplicitAmbient = (L,R) -> (
    if #L != 4 and #L != 5 then error "expected four parameters, optionally followed by n";
    if #L == 5 then (
        if L#4 =!= numgens R and L#4 =!= R then
            error "the number of character variables does not agree with the input";
        );
    )


---------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------------------------------------------------
--Torus equivariant splitting of bundles of principal parts on P^1 and duals of these bundles [KMRR-J]
---------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------------------------------------------------


--Input:
--prime p and integer n
--Output:
--smallest integer e such that n < p^e

boundq = (p, n) ->(
    counter := 0; q := 1;
    while n >= q do (counter = counter + 1; q = p*q);
    counter
    )


--Input:
--prime p, integer s, integer r>=1, and 0<=i<=r-1
--Output:
--xi_{r}^{s}(i), using the periodic recursion preceding Theorem 1.2 [KMRR-J]


xiShift = (p,s,r,i) -> (
    -- Rule (2) preceding Theorem 1.2 [KMRR-J] applies to every integer s.
    -- Reduce at once modulo the smallest power q >= r, including negative s.
    q := p^(boundq(p,r-1));
    s = s % q;
    if s <= r then return if i < s then s-r else s;   -- Rule (1) preceding Theorem 1.2 
    q' := q//p;
    r1 := r % q';
    i1 := i % q';
    if i1 < r1 then xiShift(p,s,r1,i1)    -- Rule (3) preceding Theorem 1.2 
    else xiShift(p,s-r,q'-r1,i1-r1) -- Rule (3) preceding Theorem 1.2 
    )



--Input:
--prime p, integer d>=0, integer k>=1, 0<=i<=k-1
--Output:
--result of the involution sigma^{p,d}(i)

sigmaInvolution = (p,d,k,i)->(
    xiShift(p, d+1,k+1, i)+ (k-i)
    )

--Input:
--prime p, and integers d,k
--Optional Input:
--Multidegrees boolean value defaulted to false
--Output: 
--the splitting type as a direct sum of line bundles for the bundle of principal parts P^k(O(d))
--over P^1 over a field of characteristic p 
--If Multidegrees is false, then the output is a list of the twists that appear for the splitting type
--If Multidegrees is true, then the output is a list whose entries are lists of three integers
--the first entry in each entry is the corresponding twist for the line bundle
--the second and third entry in each entry are the multidegrees arising from a torus action upon choosing coordinates for P^1
--This function is based off Theorems 1.1, 1.2, and 4.1
splittingPrincipalParts = method(Options => {Multidegree => false})

splittingPrincipalParts(ZZ,ZZ,ZZ) := opts -> (p,d,k)->(
    checkCharacteristic p;
    if k < 0 then error "expected order k >= 0";
    --First characteristic p > 0 cases
    if(p> 0)then (
        if (not (opts.Multidegree)) then (return sort for i from 0 to k list (d-i-sigmaInvolution(p,d,k,i)))
        else (return sort for i from 0 to k list {(d-i-sigmaInvolution(p,d,k,i)),i,sigmaInvolution(p,d,k,i)}));
    --Now characteristic 0
    --First without multidegrees
    if (not (opts.Multidegree)) then(
        if ((d<=-2)or(d>=k)) then( return for i from 0 to k list (d-k))
        else (return join(for i from 0 to (k-d-1) list (-k-1), for i from 0 to d list 0))
        );
    --Now with multidegrees
    if ((d<=-2)or(d>=k)) then(return for i from 0 to k list {d-k,k-i ,i})
    else (return join(for i from 0 to (k-d-1) list {-k-1, k-i, d+1+i}, for i from 0 to d list {0,d-i,i}))
    )


--Input:
--a list of integers
--Output:
--the list with the integers shifted by -n

singleshiftn = (list1, n) ->(for i from 0 to (#list1-1) list (list1#i-n))
    

--Input:
--a list of lists of three integers list3 and an integer n
--in the list, the first entry of each entry is an internal degree and the second and third entries of each entry are multidegrees
--Output:
--the list with the first entries (internal degrees) shifted by -n
--This function will be used in multidegreeSplit() to adjust factors due to tensoring by O(-n)

shiftn = (list3, n) ->(for i from 0 to (#list3-1) list ({list3#i#0-n, list3#i#1, list3#i#2}))
    

--Input: 
--list3 a list of lists of three integers, a power of a prime q = p^d, and integers a,det1
--in list3, the first entry of each entry is an internal degree and the second and third entries of each entry are multidegrees
--Output:
--the list obtained by adjusting the multidegrees by tensoring with F^q(D^aU)\otimes det(U)^det1

tensorfqa = (list3, q, a, det1) ->(
    --list of divided multidegrees
    dividedp := compositions(2, a);
    --list of frobenius multidegrees of D^aU
    fqa := for i from 0 to a list ({dividedp#i#0*q, dividedp#i#1*q});
    --this will be the new list to be returned
    newlist := flatten for i from 0 to (#fqa -1) list(
        for j from 0 to #list3-1 list ({list3#j#0, list3#j#1+fqa#i#0+det1, list3#j#2+fqa#i#1+det1})
	);
    newlist
    )

--Input:
--prime p (or p = 0), and integers d,r
--Optional Input:
--Multidegrees boolean value defaulted to false
--Output: 
--the splitting type as a direct sum of line bundles for the bundle F_r^d over a field of characteristic p as introduced in [KMRR-J] 
--If Multidegrees is false, then the output is a list of the twists that appear for the splitting type
--If Multidegrees is true, then the output is a list whose entries are lists of three integers
--the first entry in each entry is the corresponding twist for the line bundle
--the second and third entry in each entry are the multidegrees arising from a torus action upon choosing coordinates for P^1
--This function implements the recursive description given in Theorem 3.1
splittingFdr = method(Options => {Multidegree => false})

splittingFdr(ZZ,ZZ,ZZ) := opts -> (p,d,r) ->(
    checkCharacteristic p;
    if d < 0 or r < 0 then error "expected d >= 0 and r >= 0";
    if opts.Multidegree then (return multidegreesplit(p,d,r))
    else (return splittingFdr2(p,d,r))
    )

--Input:
--prime p (or p = 0), and integers d,r
--Output:
--the splitting type as a direct sum of line bundles of the bundles F^d_r over a field of characteristic p
--the output is a list of the twists that appear in the splitting type

splittingFdr2 = (p,d,r) ->(
    --In characteristic 0, if d<=r the bundle is a direct sum of r copies of O(-(d-r+1))
    --If r>d, then the bundle is a direct sum of d+1 copies of O(0)
    if (p==0) then(
	if (r<=d) then( return  (for i from 1 to r list (-(d-r+1))));
	if (r>d) then( return  (for i from 0 to d list 0))
	);
    --In this case the bundle is 0, so the splitting type is empty
    if (r<=0) then return {};
    --In this case the bundle is D^dU \otimes O
    if (d<r) then(return (for i from 0 to d list 0));
    --In this case the splitting agrees with the characteristic 0 case
    if (d<p) then return (for i from 0 to r-1 list (-(d-r+1)));
    --The rest of the function is using Theorem 3.1
    --We first compute some relevant quantities
    e := boundq(p,r);
    q := p^e;
    q' := p^(e-1);
    --These are two of the remaining three remaining cases of the theorem
    if d >= q+r then (
        shift := ((d-r)//q)*q;
        return singleshiftn(splittingFdr2(p,d-shift,r),shift);
        );
    if (d >= (q)) then (return join((for i from q to d list -q),(for i from (d-r+1) to (q-1) list (r-q))));
    --This case is no longer in the theorem but can be derived from cases 2 and 4
    if d >= q'+r then (
        smallShift := ((d-r)//q')*q';
        return singleshiftn(splittingFdr2(p,d-smallShift,r),smallShift);
        );
    --The remaining case is more complicated
    a := r//q';
    r2 := (a+1)*q'-r;
    q2 := p^(boundq(p, r2));
    part1 := splittingFdr2(p, (d-a*q'), (r-a*q'));
    part2 := singleshiftn(splittingFdr2(p, (d-r+q2), r2), r2-q2);
    return flatten(join((for i from 1 to (a+1) list part1),(for i from 1 to a list part2)))
    )


--Input:
--prime p(or p = 0), and integers d,r
--Output:
--the splitting type as a direct sum of line bundles for the bundles F^d_r over a field of characteristic p
--the output is a list whose entries are lists of three integers
--the first entry in each entry is the corresponding twist for the line bundle
--the second and third entry in each entry are the multidegrees arising from a torus action upon choosing coordinates for P^1
--This function implements the recursive description given in Theorem 3.1

multidegreesplit = (p, d, r) ->(
    --In characteristic 0,  Fdr = det(U) tensor (Sym^(b-1)U) tensor O(-(d-r+1)) or if r>d is just D^dU(0)
    if p==0 then(
	if (r<= d) then return (for i from 0 to (r-1) list {-(d-r+1), (d-i), (d-r+1+i)});
	if (r > d) then return (for i from 0 to d list {0, d-i, i})
	);
    --The remaining code is for char k = p > 0
    --declare lists locally
    list1 := {};
    list2 := {};
    --these two cases are the base case for the recursion
    if(r<=0)then return {};
    if (d< r)then( 
	list1 = compositions(2,d);
	return (for i from 0 to #list1-1 list {0, list1#i#0, list1#i#1});
	);
    if (d<p)then return for i from 0 to r-1 list ({-(d-r+1),d-i,d-(r-1-i)});
    --the other cases depend on q' and q
    --where q'<=r<q
    e := boundq(p, r);
    q := p^e;
    q' := p^(e-1);
    if (d >= (q+r)) then (
	--print "case A";
	shift := ((d-r)//q)*q;
	list1 = multidegreesplit(p,d-shift,r);
	return shiftn(tensorfqa(list1,0,0,shift),shift) 
	);
    --this case is not recursive
    if (d >= q) then (
	--print "case B";
	list1 = shiftn(tensorfqa({{0,0,0}}, 1, d-q, q), q);
	list2 = shiftn(tensorfqa({{0,0,0}}, 1, r-2-(d-q), d-r+1),q-r);
	return join(list1, list2)
	);
    if (d >= q'+r) then (
	--print "Case c";
	smallShift := ((d-r)//q')*q';
	list1 = multidegreesplit(p,d-smallShift,r);
	return shiftn(tensorfqa(list1,0,0,smallShift),smallShift)
	);
    --Otherwise r<=d<=q'+r-1
    --this is for the final case, for which we also need a such that aq' <= r <= (a+1)q'
    a := r//q';
    r2 := (a+1)*q'-r;
    q2 := p^(boundq(p, r2));
    list1 = multidegreesplit(p, (d-a*q'), (r-a*q'));
    list1 = shiftn(tensorfqa(list1,q',a,0),0);
    list2 = tensorfqa((multidegreesplit(p, (d-r+q2), ((a+1)*q'-r))), q', (a-1), q'-q2);
    list2 = shiftn(list2,((a+1)*q'-r-q2));
    return join(list1, list2)
    )


--Input:
--prime p, and integers m,k
--Optional Input:
--Multidegrees boolean value defaulted to false
--Output: 
--the splitting type as a direct sum of line bundles for the bundle of principal parts P^k(O(m))
--over P^1 over a field of characteristic p 
--If Multidegrees is false, then the output is a list of the twists that appear for the splitting type
--If Multidegrees is true, then the output is a list whose entries are lists of three integers
--the first entry in each entry is the corresponding twist for the line bundle
--the second and third entry in each entry are the multidegrees arising from a torus action upon choosing coordinates for P^1
--This function is based off the following description of P^k(O(m)) in terms of Fdr
--If m >=k+1, then P^k(O(m)) = (F^m_{k+1})^*\otimes L_{m,m}
--If -1 <= m <= k, then P^k(O(m))= Sum_{i=0}^m(L_{i,m-i}(0))+Sum_{i=0}^{k-1-m}(L_{m+1+i, k-i}(-k-1))
--If m<=-2, then P^k(O(m)) = F^{k-1-m}_{k+1}\otimes L_{m+1, m+1}(-k-1)
splittingPrincipalParts2 = method(Options => {Multidegree => false})

splittingPrincipalParts2(ZZ,ZZ,ZZ) := opts -> (p,m,k)->(
    list1:= {};
    if not opts.Multidegree then(
	if (m>= (k+1)) then(
	    list1 = splittingFdr2(p,m,k+1);
	    return (for i from 0 to (#list1-1) list -list1#i) 
	    );
	if ((m<=k)and(m>=-1)) then(
	    return join((for i from 0 to m list 0),(for i from 1 to (k-m) list (-k-1)))
	    );
	if (m<=-2) then(
	    list1 = splittingFdr2(p, (k-1-m),(k+1));
	    return (for i from 0 to (#list1-1) list (list1#i -k -1))
	    )
	);
    if opts.Multidegree then(
	if (m>=(k+1)) then(
	    list1 = multidegreesplit(p, m, k+1);
	    return (for i from 0 to (#list1-1) list ({-list1#i#0, (-list1#i#1 + m),(-list1#i#2 + m)}))
	    );
	if ((m<=k) and (m>=-1)) then (
	    return join((for i from 0 to m list ({0, i, m-i})), (for i from 0 to (k-1-m) list ({(-k-1), m+1+i, k-i})))
	    );
	if (m<=-2) then(
	    list1 =  multidegreesplit(p, (k-1-m), (k+1));
	    return (for i from 0 to (#list1-1) list ({list1#i#0-k-1, list1#i#1 +m+1 , list1#i#2 +m+1}))
	   )
	)
    )


-- The following code is used to test the correctness of splittingFdr  by computing the splitting type directly

--Input:
-- a list of integers {d_1, ..., d_k}
--Output:
--returns multinomial Sum(d_i) choose {d_1,...,d_k}
--This function also exists in the SpechtModule Package but is redefined here

multi = (numblist)->(
    n := sum(numblist);
    N := n!;
    for i from 0 to #numblist - 1 do(
	 N = N/((numblist#i)!); 
	 );
    return N;
    )
 
--This function compares two compositions, and returns true if all of the entries of  
--list1 are greater than or equal to the entries in list2
--Input:
--List of integers of the same length
--Output: 
--Boolean true or false

Compare = (list1, list2) ->(
    bool := true;
    if (#list1 == #list2)
    then for i from 0 to #list1-1 do (if list2#i>list1#i then bool = false)
    else bool = false;
    bool
    )

--Input:
--A polynomial ring S=k[x_1..x_n]=Sym(V) and integers d,r.
--Output:
--The map (as a matrix) of free modules D^dV\otimes S to D^(d-r)V \otimes S(r)
--given by comultiplication and the natural map from divided to symmetric powers

Comult = (S,d,r) -> (
    --This set indexes the basis for D^dV
    comps1 := compositions(# gens S, d);
    --This set indexes the basis for D^(d-r)V
    comps2 := compositions(# gens S, d-r);
    --This is the function which will be used to define the matrix
    fun := (i, j) -> (
	if (Compare(comps1#j, comps2#i))
	--The multinomial coefficient appears from the natural map from divided to symmetric powers
	--The other part of the code is just to build the correct monomial
	then multi(for k from 0 to ((# gens S)-1) list comps1#j#k-comps2#i#k)*product(for k from 0 to ((# gens S)-1) list ((gens S)#k)^((comps1#j#k)-(comps2#i#k)))
	else 0 
	);
    map(S^#comps2, S^#comps1, fun)
    )

--Input:
--A polynomial ring S=k[x_1..x_n]=Sym(V) and integers d,r
--Output:
--Fdr the kernel of the comultiplication map D^dV\otimes S to D^(d-r)V\otimes S(r)
--given by comultiplication and the natural map from divided to symmetric powers

Fdr = (S, d, r)->(
    return ker(Comult(S, d, r))
    )

--Input:
--Integers d,r
--Output:
--multidegrees for D^dU(r) = {{r,d,0}, {r,d-1,1},...,{r,0,d}}

DdU = (d,r)->(
    for i from 0 to d list ({r,d-i, i})
    )

--Input:
--Multigraded polynomial ring S = k[x,y, Degrees=> {{1,-1,0},{1,0,-1}}] = Sym(U) and integers d,r
--Output: 
--Multigraded module Fdr the kernel of the comultiplication map D^dV\otimes S to D^(d-r)V\otimes S(r)
--given by comultiplication and the natural map from divided to symmetric powers

gradedFdr = (S, d, r) ->(
    --get matrix from comult
    mat := Comult(S,d,r);
    deg1 := DdU(d, 0);  --compositions(d,2);
    deg2 := DdU(d-r, r);  --compositions(d-r,2);
    return ker (map(S^deg2, S^deg1, mat))
    )


---------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------------------------------------------------
-- Multiplication in the graded Green-Han-Monsky representation ring in positive characteristic
---------------------------------------------------------------------------------------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------------------------------------------------

--auxiliary Laurent polynomial ring
--keeps track of shifts and multiplicities for standard generators
--of the Han-Monsky representation ring
q := local q;
HMRing = ZZ[q,Inverses => true, MonomialOrder=>Lex]



--auxiliary function
--input: calculates the multiplication \delta_a*\delta_b in the ungraded Green-Han-Monsky representation ring.
--output: list of pairs (m,c) such that m*\delta_c is a summand of \delta_a*\delta_b in ch= p 


ungradedcj = (p,a,b) -> (
    if a > b then return ungradedcj(p,b,a);
    if b+a < p+1 or p==0 then return for i from 0 to a-1 list (1, b+a-2*i-1);
    e := boundq(p,b);
    q := p^(e-1);
    a1 := a%q; b1 := b%q;
    a0 := a//q; b0 := b//q;
    if a0+b0 < p then (
        c := 0; 
	d1 := a0; 
	d2 := a0;
        )
    else (
        c = a+b-p^e; 
	d1 = p-b0-1; 
	d2 = p-b0;
        );
    L1 := for i from 1 to d1 list (abs(a1-b1), (b0-a0+2*i)*q);
    L2 := for i from 1 to d2 list ((q-a1-b1), (b0-a0+2*i-1)*q);
    rec := ungradedcj(p,a1,b1);
    L3 := flatten apply(rec, l -> for i from 0 to d1 list (l#0, (b0-a0+2*i)*q + l#1));
    L4 := flatten apply(rec, l -> for i from 1 to d1 list (l#0, (b0-a0+2*i)*q - l#1));
    L := L1 | L2 | L3 | L4;
    if c != 0 then L = L | {(c, p^e)};
    if a1-b1 > 0 then L = L | {(a1-b1, (b0-a0)*q)};
    H := new MutableHashTable;
    for l in L do (
        if H#?(l#1) then H#(l#1) = H#(l#1) + l#0 else H#(l#1) = l#0;
        );
    idxSorted := reverse sort select(keys H, k -> H#k != 0);
    apply(idxSorted, k -> (H#k, k))
    )



--auxiliary function:  calculates the multiplication \delta_a*\delta_b in the graded Green- Han-Monsky representation ring.
--input: integers (p,a,b) with p prime 
--output: the list of c_j's such that \delta_c[-j] is a summand of \delta_a*\delta_b in characteristic p

hanMonskyPair  = method()

hanMonskyPair(ZZ,ZZ,ZZ) := (p,a,b) -> (
    L := ungradedcj(p,a,b);
    flatten apply(L, l -> for i from 1 to l#0 list l#1)
    )

--auxiliary function:  calculates the multiplication coe*\delta_a*H in the Green-Han-Monsky representation ring.
--input: integers (p,a,H,coe) with p prime, a positive integer,
--H a HashTable representing an element in the Han-Monsky ring
--coe an element in HMRing encoding the number of copies of \delta_a and their degree shift
--output: Hash Table representing the product coe * \delta_a * H



hanMonskyPair(ZZ,ZZ,HashTable,RingElement) := (p,a,H,coe) -> (
    prod := new MutableHashTable from {};
    for b in keys H do (
	cjs := hanMonskyPair(p,a,b);
	for j from 0 to #cjs-1 do
	(
	    c := cjs#j;
	    if prod#?c then prod#c = prod#c + coe * H#b * HMRing_{j} else
		prod#c = coe * H#b * HMRing_{j};
		);
	);
    new HashTable from prod
    )

--auxiliary function:  calculates the multiplication \delta_a*H in the Green-Han-Monsky representation ring.
--input: integers (p,a,H) with p prime, a positive integer,
--H a HashTable representing an element in the Han-Monsky ring
--output: Hash Table representing the product \delta_a * H

hanMonskyPair(ZZ,ZZ,HashTable) :=  (p,a,H) -> hanMonskyPair(p,a,H,1_HMRing)


--auxiliary function:  calculates the multiplication H1*H2 in the Green-Han-Monsky representation ring.
--input: integers (p,H1,H2) with p prime, a positive integer,
--H1,H2 HashTables representing two elements in the Green-Han-Monsky ring
--output: Hash Table representing the product H1*H2

hanMonskyPair(ZZ,HashTable,HashTable) :=  (p,H1,H2) ->(
    prod := new MutableHashTable from {};
    for a in keys H1 do
    (
	aH2 := hanMonskyPair(p,a,H2,H1#a);
	for c in keys aH2 do
	    if prod#?c then prod#c = prod#c + aH2#c else prod#c = aH2#c;
	);
    new HashTable from prod
    )

--user function:  this function computes the multiplication \delta_{a_1}*\delta_{a_2}*....*\delta_{a_n} in the graded Green-Han-Monsky representation ring, in ch=p
--equivalently this function gives the Jordan degree type of the monomial complete intersection (ZZ/p)[x_1,...,x_n}/(x_1^{a_1}, …, x_n^{a_n}) with respect to the linear element x_1+...+x_n
--input: (p, L) p prime and L={a_1,a_2 ... a_n} list of integers 
--output:Hash Table representing the product  \delta_{a_1}*\delta_{a_2}*....*\delta_{a_n} 



hanMonsky = method()

hanMonsky(ZZ,List) := (p,L) -> (
    checkCharacteristic p;
    checkExponents L;
    H := new HashTable from {1 => 1_HMRing};
    -- Factors of length one are units. Small factors keep intermediate tables small.
    for a in sort select(L, a -> a > 1) do H = hanMonskyPair(p,a,H);
    H
    )


   
-----------------------------------------------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------
-- Lefschetz properties for monomial complete intersections in positive characteristic [KMRR-L]
----------------------------------------------------------------------------------------------------------
-----------------------------------------------------------------------------------------------------------


--auxiliary function
--Input: a list of integers L={a_1,...,a_n}
--Output: smallest integer k such that 2^{k+1} is bigger than the nim sum of a_1 ... a_n


boundNim = (L) ->(
    m := max L;
    counter := boundq(2,m)-1;
    a := sum for i from 0 to #L-1 list L#i//(2^counter);
    while a%2 == 0 and counter>0  do (
	counter = counter - 1; 
	a = sum for i from 0 to #L-1 list L#i//(2^counter)
	);
    counter
    )

--auxiliary function
--Input: integers q and x
--Output: the remainder r of x divided by 2q if this is less than q, -infinity if r=2q-1, and 2q-2-r otherwise

theta = (q,x) -> (
    r := x%(2*q);
    if r<q then r
       else if r<2*q-1 then 2*q-2-r
       else -infinity
)

--------------------------------------------------------
---- Weak Lefschetz Property (WLP)----------------------
--------------------------------------------------------


--auxiliary function
--Input: prime p, integer a representing element \delta_a, hash table H representing element in Han-Monsky ring
--Output: hash table representing for each summand \delta_c the lowest shift j such that
--        \delta_c(-j) appears in the product \delta_a * H

hmMinPair = (p,a,H) -> (
    prod := new MutableHashTable from {};
    for b in keys H do (
	cjs := hanMonskyPair(p,a,b);
	for j from 0 to #cjs-1 do
	(
	    c := cjs#j;
	    if prod#?c then prod#c = min(prod#c,j + H#b) else
		prod#c = j + H#b;
		);
	);
    new HashTable from prod
    )

--auxiliary function
--Input: prime p, list L of integers a indexing generators \delta_a of the Han-Monsky ring
--Output: hash table representing for each summand \delta_c the lowest shift j such that
--        \delta_c(-j) appears in the product \delta_a indexed by a in L



hmMinShifts = (p,L) -> (
    H := new HashTable from {1 => 0};
    for a in sort select(L, a -> a > 1) do H = hmMinPair(p,a,H);
    H
    )



--auxiliary function
--Input: prime p, list L of positive integers a_1,...,a_n
--Output: checks WLP for k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n}) using the product in the Han-Monsky ring

hmWLP = (p,L) -> (
    H := hmMinShifts(p,L);
    s:=sum(L)-(#L);
    for r in keys H do
	if r+H#r-1 < s/2 then return false;
    return true
    )



--auxiliary function
--Input: list L of positive integers a_1,...,a_n
--Output: checks WLP for Z/2[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n}) using Theorem 1.4 [KMRR-L]

char2WLP = (L) -> (
    L = for i from 0 to #L-1 list L#i-1;
    m := max L;
    if m==0 then return true 
       else (
	   for k from boundNim(L) to  boundq(2,2*m)-1 do (
    	       q := 2^k;
    	       a := sum for i from 0 to #L-1 list theta(q, L#i);
    	       if a>2*q-2 then return false);
	   return true
	   )
    )

--auxiliary function
--Input: prime p, list L of positive integers a_1,...,a_n
--Output: checks WLP for k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n}) using the Sperner number

directWLP = (p,L) -> (
    n:= #L; s := sum(L)-n;
    x := symbol x;
    T := (ZZ/p)[x_0..x_(n-1)];
    L1 := for i to n-1 list x_i^(L#i);
    A := T/ideal(L1);--A is the artinian CI k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n})
    Sperner :=  hilbertFunction(floor(s/2),A);-- Compute the Sperner number, i.e. the maximum value of the Hilbert function of A
    l := sum for i to n-1 list x_i;		     
    L2 := append(L1,l);
    B := T/ideal(L2); -- B=A/lA
    degree B == Sperner -- Check if the dimension of B as k-vector space is equal to the Sperner number of A
    )




--This function calculates thetaq of an integer ai in the range 0 <= ai <= 2q-1
--Note: Instead of return thetaq(2q-1)= -infty, this function returns-1
--This is later accounted for in other functions
thetaQ = (q, ai) -> (
    if ((ai<0)or (ai >= 2*q)) then error "ai not in range 0<=ai<=2q-1";
    if ai <= q-1 then ai else 2*q-2-ai
    )


-- Nonnegative gap g_+(m) as in (1.3), for a list m of nonnegative integers.
-- g(m) = 2*max(m) - |m|; g_+ = max(g,0) if |m| is even, max(g,1) if |m| is odd.

gapPlus = m -> (
    s := sum m;
    g := 2*(max m) - s;
    if even s then max(0, g) else max(1, g)
    )

-- True iff inequality (1.5) holds for the q-reduction r (list rr) with
-- quotients m_i = (a_i - r_i)/q (list ms).
thetaGap = (p, q, rr, ms) -> (
    g := gapPlus ms;
    -- Automatic cases:
    --  * g_+ >= n-2, because theta_q <= q-1 gives sum <= n(q-1) <= (g_+ + 2)q - 2
    --  * some r_i = 2q-1, because theta_q(2q-1) = -infinity
    if g >= #rr - 2  or member(2*q-1, rr) then return true; 
    sum(rr, x -> thetaQ(q, x)) <= (g + 2)*q - 2
    )

-- True iff (1.5) holds for ALL q-reductions of a (for this one q).
-- Entries a_i < q have a single choice r_i = a_i (m_i = 0).
-- An entry a_i >= q has two choices:
--     r_i = a_i % q       (m_i = a_i // q)
--     r_i = a_i % q + q   (m_i = a_i // q - 1)
-- Entries with the same value are interchangeable, so for each distinct value v
-- with multiplicity c we only choose HOW MANY (u = 0..c) get the "+q" option.
-- Enumerate q-reductions without constructing their Cartesian product.
-- Each state keeps only sum(theta_q(r_i)), sum(m_i), and max(m_i).
qRedCheck = (p, q, a) -> (
    small := select(a, x -> x < q);
    big := tally select(a, x -> x >= q);
    vals := sort keys big;
    visit := null;
    visit = (k, thetaSum, quotientSum, quotientMax) -> (
        if k == #vals then (
            g := max(2*quotientMax-quotientSum, quotientSum % 2);
            return thetaSum <= (g+2)*q-2;
            );
        v := vals#k;
        c := big#v;
        rem := v % q;
        d := v // q;
        -- If rem=q-1, choosing rem+q makes theta_q=-infinity.
        -- All those reductions satisfy the inequality automatically.
        lastChoice := if rem == q-1 then 0 else c;
        for u from 0 to lastChoice do (
            nextMax := max(quotientMax, if u < c then d else d-1);
            if not visit(k+1, thetaSum+(c-u)*rem+u*(q-2-rem),
                         quotientSum+c*d-u, nextMax) then return false;
            );
        true
        );
    visit(0, sum small, 0, 0)
    )


-- True iff M_a satisfies WLP in characteristic p (p prime).


wlpGap = (p, a) -> (
    top := (sum a + 1) // 2; 
     m := max a;  
     q := p;
    while q <= top do (
        if q > m then return sum a <= 2*q - 2;     -- unique reduction, all larger q follow
        if not qRedCheck(p, q, a) then return false;
        q = q*p);
    true)

--------------------------------------------------------------------------------------------------------------------------------------

--method to check if a graded Artinian algebra has the Weak Lefschetz property 

hasWLP = method( Options => {GorensteinAlg => false, MonomialAlg => false, HmMethods=> false})


--user function: this function checks if the monomial complete intersection (ZZ/p)[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n}) has the Weak Lefschetz property,
--input: (p, L) p prime and L={a_1,a_2 ... a_n} list of integers 
--output: true if  k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n}) has the WLP in characteristic p, false otherwise


	 

hasWLP(ZZ,List) := opts -> (p,L) -> (
    checkCharacteristic p;
    checkExponents L;
    L = select(L, a -> a > 1);
    if #L <= 2 or p == 0 then return true;
    if opts.HmMethods then return hmWLP(p,L);
    a := apply(L, x -> x-1);
    -- Lemma 4.1 [KMRR-L]: an unbalanced degree sequence always has WLP.
    if 2*max a >= sum a then return true;
    if p == 2 then return char2WLP(L);
    wlpGap(p,a)
    )



--user function: this function checks if the graded Artinian Algebra R/I, where R=kk[x_1...x_n] with kk infinite field, has the Weak Lefschetz property 
--input: input a (standard graded) polynomial ring R and an homogeneous ideal I such that R/I is Artinian
--output: true if R/I has the Weak Lefschetz Property, false otherwise 


-- The generic rank is taken over k(c_1,...,c_n).  Multiplication
-- matrices are first computed over k in bases of the original quotient,
-- so its Groebner basis never needs rational-function coefficients.
hasWLP(PolynomialRing, Ideal) := opts -> (R,I) -> (
    if ring I =!= R then error "expected an ideal of R";
    k := coefficientRing R;
    if not isField k then error "expected a polynomial ring over a field";
    if any(degrees R, d -> d != {1}) then
        error "expected a standard graded polynomial ring";
    if not isHomogeneous I then error "expected a homogeneous ideal";
    A := R/I;
    if dim A != 0 then error "expected a nonzero Artinian algebra";
    HF := {};
    d := 0;
    h := hilbertFunction(d,A);
    while h > 0 do (
        HF = append(HF,h);
        d = d+1;
        h = hilbertFunction(d,A);
        );
    e := #HF-1;
    if e <= 0 then return true;
    Sperner := max HF;
    if opts.MonomialAlg then (
        -- For a monomial ideal, the sum of the variables tests WLP (over every base field, including finite fields).
        return degree(R/ideal(I,sum gens R)) == Sperner;
        );
    falling := false;
    for d from 0 to e-1 do (
        if HF#d > HF#(d+1) then falling = true;
        if falling and HF#d < HF#(d+1) then return false;
        );
    peak := 0;
    while HF#peak < Sperner do peak = peak+1;
    checkDegrees := {};
    if opts.GorensteinAlg then checkDegrees = {e//2}
    else (
        --If j is less the first socle degree and   A_j-> a_{j+1} is injective, then A_j'-> a_{j'+1} is injective for any j'<j
	--For any degree j after the peak of Hilbert function, if the multiplication A_j-> a_{j+1} is surcetive then  A_j'-> a_{j'+1} is surgective for any j'>j
        socleIdeal := ann ideal gens A;
        firstSocle := min flatten degrees source gens socleIdeal;
        checkDegrees = toList(min(firstSocle-1,peak)..min(peak,e-1));
        );
    n := numgens R;
    c := symbol c;
    S := k[c_0..c_(n-1)];
    K := frac S;
    Avars := gens A;
    for d in checkDegrees do (
        B := basis(d,A);
        C := basis(d+1,A);
        -- Each coordinate matrix is constant, since B and C are homogeneous bases in consecutive degrees.
        targetRank := min(HF#d,HF#(d+1));
        special := lift(((sum Avars)*B)//C,k);
	--We try first the sum of the variable as is a less expensive calculation,
	--if this rank is maximal we have the WLP, if not we check for a general linear form
        if rank special < targetRank then (
            M := sum(n, i -> S_i * sub(lift((Avars#i*B)//C,k),S));
            if rank sub(M,K) < targetRank then return false;
            );
        );
    true
    )


-- auxiliary function
-- Input: integers n,s 
-- output:list of n-tuples (a_1,....,a_n) such that a_1+.......+a_n-n=s and 2<=a_1<= ....<= a_n
   
 
-- Direct generation of partitions of s into n positive integers.
-- The returned exponents are one greater than the parts.
nTuples = (n,s) -> (
    parts := null;
    parts = (length, total, lower) -> (
        if total < length*lower then return {};
        if length == 1 then return {{total+1}};
        flatten for firstPart from lower to total//length list
            apply(parts(length-1,total-firstPart,firstPart),
                  rest -> prepend(firstPart+1,rest))
        );
    if n < 1 or s < n then {} else parts(n,s,1)
    )



-- user function:  this function lists all the monomial CI of socle degree s that fail the WLP 
-- Input: integers n,s 
-- Output: list of  n-tuples (a_1,....,a_n) such that a_1+.......+a_n-n=s and 2<=a_1<= ....<= a_n
-- such that k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n}) does not have the WLP

monomialCIsWithoutWLP = method(Options => {HmMethods=> false}) 



monomialCIsWithoutWLP(ZZ,ZZ,ZZ):= opts -> (p,n,s) -> (
    checkCharacteristic p;
    if n < 1 then error "expected n >= 1";
    if s < 0 then error "expected socle degree s >= 0";
    if p == 0 or n <= 2 or s < n then return {};
    if opts.HmMethods then  select(nTuples(n,s), L -> not hasWLP(p,L,HmMethods =>true ));
    select(nTuples(n,s), L -> not hasWLP(p,L))
    )


--------------------------------------------------------
---- Strong Lefschetz Property (SLP)----------------------
-------------------------------------------------------

--auxiliary function


dq = (q, r) -> min(r % q, q - (r % q))  


--User function: This function checks if the monomial complete intersection (ZZ/p)[x_1,...,x_n]/(x_1^{a_1},...,x_n^{a_n})  has the Strong Lefschetz Property (SLP) in characteristic p 
--
--input: (p, L) where p is prime and L={a_1,a_2 ... a_n} is a list of integers 
--output: true if  k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n}) has the SLP in characteristic p, false otherwise

 


hasSLP = method()
hasSLP(ZZ, List) := (p, L) -> (
    checkCharacteristic p;
    checkExponents L;
    L = select(L, x -> x > 1);   -- exponent 1 = trivial variable
    L = sort L;
    n := #L;
    if n <= 1 or p == 0 then return true;
    if sum L - n < p then return true;
    (A,B):=(0,0);
    if p == 2 then (
        if n >= 3 then return false;--by the SLP classification in [KMRR-L]
        --A:=L#0;B:=L#1;
        (A, B) = (L#0, L#1);                           
        return (A == 2 and odd B) or (A == 3 and B % 4 == 2));-- by Theorem 6.8 [KMRR-L]  
    if n == 2 then (
        (A, B) = (L#0, L#1);                           -- Thm 6.9 [KMRR-L] or  Theorem 3.2 [Nicklasson'17]
        q := 1; while q*p <= A do q = q*p;
        if dq(p*q, B) < A-1 then return false;
        if A < p then return true;
        return dq(q, A) == (q-1)//2 and dq(q, B) == (q-1)//2);
    an := last L -1;                                           -- Thm 6.10 [KMRR-L]
    an >= p and sum drop(L, -1)-(n-1) <= dq(p, an+1))






----------------------------------------------------------------------------------------------------------------------
----------------------------------------------------------------------------------------------------------------------
--Computations of sheaf cohomology for divided powers of the cotangent sheaf on projective space [KMRR-C]
----------------------------------------------------------------------------------------------------------------------
----------------------------------------------------------------------------------------------------------------------


--Input: prime integer p, and list of non-negative integers less than p list1
--list1 corresponds to a positive integer written in base p
--Output: the corresponding integer now in base 10
basep10 = (p, list1) ->(sum(for i from 0 to #list1-1 list list1#i*p^(#list1-1-i)))
    


--Input: prime integer p and an integer num
--Output: a list of non-negative integers less than p
--This list corresponds to num written in base p
base10p = (p, num) ->(
    counter := 0;  while num >= p^counter do (counter = counter+1);
    list1 := {};
    num1 := num;
    for i from 0 to counter-1 do (list1 = append(list1, num1//p^(counter-1-i)); num1 = num1%p^(counter-1-i));
    list1
    )

--q-truncated Schur functor code

--The following code is used to compute certain characters or the sum of the coefficients of monomials for those characters

--Input: q = p^e a power of an integer prime or q = 0, positive integer d,
--and R=n or R = ZZ[x_1..x_n] either a positive integer or a polynomial ring
--Output: If R is a polynomial ring, then the function outputs the q-truncated symmetric polynomial
--where the q=0 is interpreted to be not truncated
--If R=n an integer then, the output is the number of monomials in this polynomial
--(i.e. the sum of the coefficients of the monomial terms in this polynomial)

hqd = (q,d,R) -> (
    dimensions := instance(R,ZZ);
    n := if dimensions then R else numgens R;
    zero := if dimensions then 0 else 0_R;
    if d < 0 then return zero;
    if q > 0 and d > n*(q-1) then return zero;
    if dimensions then (
        if q == 0 or d < q then return binomial(d+n-1,n-1);
        return sum for j from 0 to min(n,d//q) list
            (-1)^j*binomial(n,j)*binomial(d-j*q+n-1,n-1);
        );
    if q == 0 or d < q then return sum(compositions(n,d), c -> R_c);
    -- Generate only bounded compositions, rather than generating and discarding
    -- every unrestricted monomial of degree d.
    bounded := null;
    bounded = (length,total) -> (
        if length == 1 then return {{total}};
        flatten for a from max(0,total-(length-1)*(q-1)) to min(q-1,total) list
            apply(bounded(length-1,total-a), c -> prepend(a,c))
        );
    sum(bounded(n,d), c -> R_c)
    )



--Input: q=p^e a power of a prime integer p or q = 0, positive integers a,b,
--and R=n or R = ZZ[x_1..x_n] either a positive integer or a polynomial ring
--Output: If R is a polynomial ring, then the function outputs the q-truncated Schur polynomial for (a,b)
--where the q=0 is interpreted to be not truncated
--If R=n an integer then, the output is the sum of the coefficients of the monomial terms in this polynomial

sqab = (q,a, b, R) ->(hqd(q, a, R)*hqd(q, b, R)-hqd(q, a+1, R)*hqd(q, b-1, R))
    

--Input: prime integer p, positive integer d, integer e
--and R=n or R = ZZ[x_1..x_n] either a positive integer or a polynomial ring
--Output: If R is a polynomial ring, then the function outputs 
--the character Phi_{d,e} used in Theorem 1.5 [KMRR-C]
--If R=n an integer then, the output is the sum of the coefficients of the monomial terms in this polynomial

psipab = (p, d, e, R) -> (sum for i from 0 to (d//p+1) list sqab(p,e+i*p, d-i*p,R))

--Inputs: q = p^e a power of a prime integer p
--and R=n or R = ZZ[x_1..x_n] either a positive integer or a polynomial ring
--Output: If R is a polynomial ring, then the output is the q-Frobenius map induced on the ring of characters
--i.e. x_i -> x_i^q
--If R is an integer, then the identity map on the ring of integers is returned
--(Frobenius doesn't affect the sum of coefficients of monomials and likewise does not affect
--dimension of a vector space)
qFrob = (q, R) -> (
    --needed in code when called in case where dimension is being calculated
    --in which case Frobenius does not affect dimension
    if instance(R, ZZ) then return map (ZZ,ZZ);
    n := numgens R;
    return map(R,R, (for i from 0 to n-1 list R_i^q))
    )


--User function
--Input: List of 5 integers l, first entry is 0 or 1 the cohomological degree i, second entry is a prime p
--third entry is a positive integer d, fourth entry is an integer e (These entries correspond to the
--sheaf D^d Omega(d+e)), and the fifth entry is a positive integer which is the number of variables in the
--character ring (or the dimension of the corresponding projective space minus 1)
--Optional Inputs: polynomial ring R = ZZ[x_1..x_n] (ring of characters)
--and FindCharacter boolean value defaulted to false
--Output: If FindCharacter is false and a polynomial ring R is not inputted, then the dimension of the cohomology
--group H^i(D^d Omega(d+e)) where Omega is the cotangent sheaf of projective space P^{n-1} over a field of characteristic p
--If FindCharacter is true then the character for this cohomology group is outputted instead
--If R is inputted, then the character is over this ring

recursiveDividedCohomology = method(Options => {FindCharacter => false})


recursiveDividedCohomology(List) := opts -> L -> (
    if #L != 5 then error "expected {i,p,d,e,n}";
    R := L#4;
    checkCohomologyData(L,R,true);
    if opts.FindCharacter and instance(R,ZZ) then (
        x := symbol x;
        R = ZZ[x_1..x_R,Inverses=>true,MonomialOrder=>Lex];
        );
    recursiveDividedCohomology2(L#0,L#1,L#2,L#3,R)
    )

recursiveDividedCohomology(List,PolynomialRing) := opts -> (L,R) -> (
    checkExplicitAmbient(L,R);
    checkCohomologyData(L,R,true);
    recursiveDividedCohomology2(L#0,L#1,L#2,L#3,R)
    )



--Input: the cohomological degree i (0 or 1), a prime integer p, positive integer d, integer e,
--and R which is either a positive integer n or a polynomial ring ZZ[x_1,...,x_n]
--Output:If R=n an integer, then the dimension of H^i(P^{n-1}, D^d Omega(d+e)) is returned
--If R is a polynomial ring, the character of this sheaf cohomology group is returned instead 

-- A local cache shares recursive subproblems and truncated symmetric polynomials.
-- It is released after a single call (or a cohomology table) is complete.
dividedCohomologyComputer = (p,R) -> (
    n := if instance(R,ZZ) then R else numgens R;
    zero := if instance(R,ZZ) then 0 else 0_R;
    values := new MutableHashTable;
    symmetric := new MutableHashTable;
    h := (q,d) -> (
        key := (q,d);
        if not symmetric#?key then symmetric#key = hqd(q,d,R);
        symmetric#key
        );
    schur := (q,a,b) -> h(q,a)*h(q,b)-h(q,a+1)*h(q,b-1);
    frob := if p > 0 then qFrob(p,R) else null;
    psi := (d,e) -> sum for j from 0 to d//p list schur(p,e+j*p,d-j*p);
    rec := null;
    compute := null;
    rec = (i,d,e) -> (
        key := (i,d,e);
        if not values#?key then values#key = compute(i,d,e);
        values#key
        );
    compute = (i,d,e) -> (
        if i < 0 or i >= n then return zero;
        if n == 2 then (
            -- R = det(V) tensor O(-1); both determinant factors matter.
            if i == 0 then return (det1 R)^d*h(0,e-d);
            if d-e-2 < 0 then return zero;
            if e < -1 then checkLaurent R;
            return (det1 R)^(e+1)*h(0,d-e-2);
            );
        if i == n-1 then (
            if e > -n then return zero;
            checkLaurent R;
            dual := dualL R;
            return (det1 R)^(-1)*(dual(h(0,-e-n))*h(0,d)
                                -dual(h(0,-e-n-1))*h(0,d-1));
            );
        if i > 1 or e < -1 then return zero;
        if p == 0 or d < p then (
            if i == 0 then return if e >= d then schur(0,e,d) else zero;
            return if e <= d-2 then schur(0,d-1,e+1) else zero;
            );
        -- Equation (2.7) and Theorem 1.5 [KMRR-C].
        if e <= d-2 then return rec(1-i,e+1,d-1);
        answer := zero;
        for a from 0 to d//p do (
            for b from max(-1,(d-a*p+e-2*n*(p-1))//p) to (e+d-a*p)//p do (
                factor := psi(d-a*p,e-b*p);
                if factor != 0 then answer = answer + factor*frob(rec(i,a,b));
                );
            );
        answer
        );
    rec
    )

recursiveDividedCohomology2 = (i,p,d,e,R) ->
    (dividedCohomologyComputer(p,R))(i,d,e)



--Input: positive integer m and nR which is a polynomial ring ZZ[x_1..x_n] or the number of variables n
--Output: If nR is a polynomial ring, then the output is the m-th Nim polynomial
--otherwise the output is the sum of the coefficients in the Nim polynomial
NimPoly = (m,nR) ->(
    --base case
    if m == 0 then return 1;
    --Recursive Case
    bool1 := instance(nR, ZZ);
    n := 0;
    if bool1 then n = nR else n = numgens nR;
    --indexing set all integers, i, with same parity of m such that 0 <= i <= min{m, n//2}
    --Nm is the integer (sum of monomials in the m-th Nim polynomial)
    --or is the m-th Nim polynomial
    Nm := sum for i from 0 to min({m, (n//2)}) list(
	if (((m-i)%2) == 0) then(
	    hqd(2, 2*i, nR)*(qFrob(2, nR))(NimPoly(((m-i)//2), nR))
	    )
	else(continue)
        );
    
    return Nm 
    )


--Input: A non-negative integer d
--Output: A list of lists of three integers
--This list is the index set defined in Theorem 1.4 [KMRR-C]
--This function will be used in nimDividedCohomology
Deltad = (d) -> (
    --the set of q-values appearing are all of the values q=2^r<=d with r>=1;
    --this loops over the exponent r
    r := 1;
    --this is the list to be returned
    delta := flatten while 2^r <= d list(
	q := 2^r;
	-- for a fixed q value, the (q, m, j) that are members of the set satisfy
	-- m+j <= floor((floor(d/q)-1)/2)
	--thus we should include all compositions (m,j) <= floor((floor(d/q)-1)/2)
	t := (((d//q)-1)//2);
	r = r+1;
	flatten for i from 0 to t list (
	    comps := compositions(2, i);
	    for j from 0 to #comps-1 list (
	        {q, comps#j#0, comps#j#1}
		)
	    )
	);
    delta
    )

--User function
--Input: non-negative integer i,  d, integer e, 
--Optional Inputs: polynomial ring R = ZZ[x_1..x_n] (ring of characters) or an integer n the number of variables
--and FindCharacter boolean value defaulted to false
--Output: If FindCharacter is false and a polynomial ring R is not inputted, then the dimension of the cohomology
--group H^i(D^d Omega(d+e)) where Omega is the cotangent sheaf of projective space P^{n-1} over a field of characteristic 2
--If FindCharacter is true then the character for this cohomology group is outputted instead
--If R is inputted, then the character is over this ring
nimDividedCohomology = method(Options => {FindCharacter => false})


nimDividedCohomology(ZZ,ZZ,ZZ,ZZ) := opts -> (i,d,e,n) -> (
    checkCohomologyData({i,2,d,e},n,true);
    if not opts.FindCharacter then return nimDividedCohomology2(i,d,e,n);
    x := symbol x;
    R := ZZ[x_1..x_n,Inverses=>true,MonomialOrder=>Lex];
    nimDividedCohomology2(i,d,e,R)
    )

nimDividedCohomology(ZZ,ZZ,ZZ,PolynomialRing) := opts -> (i,d,e,R) -> (
    checkCohomologyData({i,2,d,e},R,true);
    nimDividedCohomology2(i,d,e,R)
    )



--Input: non-negative integer i,d, and integer
--and R which is either a polynomial ZZ[x_1..x_n] or the number of variables n
--Output: 
nimDividedCohomology2 = (i,d,e,R) -> (
    n := if instance(R,ZZ) then R else numgens R;
    -- The Nim formula is for H^0,H^1 with e >= -1. Treat all other
    -- degrees, and the projective line, by the elementary formulas.
    if n == 2 or i < 0 or i > 1 or e < -1 then
        return recursiveDividedCohomology2(i,2,d,e,R);
    --Change to case e>=d-1
    if (e < d-1) then (return nimDividedCohomology2(1-i, e+1, d-1, R));
    --Change H^0 calculation to H^1 calculation
    if (i == 0) then return (sqab(0, e,d,R) + nimDividedCohomology2(1, d, e,R));
    --this is the index set, Delta_d, for the summation
    --each entry is of the form (q, m, j) as in the statement of Theorem  1.4 [KMRR-C]
    delta := Deltad(d);
    --Loop to compute elements in sum
    poly1 := sum for i from 0 to #delta-1 list( sqab(delta#i#0, (e-((2*delta#i#1-2*delta#i#2-1)*delta#i#0)), (d-((2*delta#i#1+2*delta#i#2+1)*delta#i#0)), R) * ((qFrob(2*delta#i#0,R))(NimPoly(delta#i#1,R))) );
    --this polynomial is the character to eventually be returned
    return poly1;
    )

-------------------------------------------------------------------------
-- Generating functions for the Cohomology------------------------
-----------------------------------------------------------------------------



--inv1u(x, m, N)
--
--1/(1-x^m) truncated at N
--1 + x^m + x^{2m} + ... + x^{(floor(N/m))*m}
inv1u = (x,m,N) -> sum for i from 0 to N // m list x^(i*m)


-- hq(x, q, n)
--
--Computes h^{(q)}(x)|_{z_i=1}
--sum of complete symmetric polynomials evaluated at 1
hq = (x,q,n) -> (sum for i from 0 to q-1 list x^i)^n



-- This function gives as a list of matrices {N_0,...,N_k} 
-- where N_a is the matrix of "multiply by phi_a" on the Verlinde algebra V_k, in the basis phi_0,...,phi_k: the column b of N_a holds the coordinates of phi_a * phi_b.
verlindeMatrices = k -> (
    -- N_0 is the identity (phi_0 is the unit of the algebra)
    N0 := id_(ZZ^(k+1));
    -- N_1: phi_1*phi_b = phi_{b-1} + phi_{b+1}, with phi_{-1} = phi_{k+1} = 0
    N1 := matrix table(k+1, k+1, (b,c) -> if c == b-1 or c == b+1 then 1 else 0);
    Ns := {N0, N1};
    -- phi_1*phi_a = phi_{a+1} + phi_{a-1}, so phi_{a+1} = phi_1*phi_a - phi_{a-1},so N_{a+1} = N_1*N_a - N_{a-1}..
    for a from 1 to k-1 do Ns = append(Ns, N1*Ns#a - Ns#(a-1));
    -- for k = 0 the list {N_0,N_1} is one entry too long so we take only the k+1 matrices:
    take(Ns, k+1))

-- verlindeCohomology(n, p, logN)
-- Main function. Computes G(u^2, v) truncated at degree N = p^logN.

verlindeCohomology = (n,p,logN) -> (
    if not all({n,p,logN}, a -> instance(a,ZZ)) then error "expected integer parameters";
    checkAmbient n;
    checkCharacteristic p;
    if p == 0 then error "expected a positive prime characteristic";
    if logN < 1 then error "expected logN >= 1";
    N := p^logN;                              -- truncation order
    t := local t; u := local u; v := local v;
    R0 := ZZ[t];                              -- t counts the degree in z 
    T := R0/ideal(t^N);                       -- series in t, truncated
    tt := T_0;                                
    S := ZZ[u,v]/ideal(u^N, v^N);             -- ring for G(u^2, v), truncated
    uu := S_0;  vv := S_1;


    Na := verlindeMatrices(p-2);                -- V_{p-2}: gives A_c
    Nb := verlindeMatrices(2*p-2);              -- V_{2p-2}: its even part V'_{p-1} gives Theta, Theta'

    -- matrices of multiplication by phi(t) = sum_a t^a phi_a (resp. sum_a t^a phi_{2a})
    PhiA := sum for a from 0 to p-2 list tt^a * sub(Na#a, T);
    PhiB := sum for a from 0 to p-1 list tt^a * sub(Nb#(2*a), T);

    -- apply phi(t)^n to phi_0 (column 0): coordinates of phi(t)^n in the basis phi_c
    vA := (PhiA^n)_{0};
    vB := (PhiB^n)_{0};
    -- STEP 1: Compute Theta, Theta' and A_c
    Ac := c -> vA_(c-1,0);                    -- A_c = theta^{p-2,c-1} at z = 1
    Z := vB_(0,0);                           -- Theta  = coefficient of phi'_0,     
    Zp := vB_(2*(p-1),0);                    -- Theta' = coefficient of phi'_{p-1}, 
    -- STEP 2: Extract even- and odd-degree parts .
    tpart := (f, par) -> (
        F := lift(f, R0);
        sub(sum for d from 0 to N-1 list
                if d % 2 == par then coefficient((R0_0)^d, F)*(R0_0)^d else 0_R0, T));
    Zeven  := tpart(Z,0); 
    Zodd  := tpart(Z,1);
    ZPeven := tpart(Zp,0); 
    ZPodd := tpart(Zp,1);  
    -- STEP 3: Build the 2x2 matrix B(t) the iterated product BB and K = BB(t) * [1, 0]^T
    B := matrix{{Zeven,ZPodd},{Zodd,ZPeven}};
    frob := (q, M) -> sub(M, {tt => tt^q});     -- Frobenius F^q on series in t: t -> t^q
    K := (product for r from 1 to logN list frob(p^r, B)) * matrix{{1_T},{0_T}};

    -- STEP 4: Build N(u^2,v)  
    Ncc := c -> Ac(c)*K_(0,0) + Ac(p-c)*K_(1,0);

    toS := map(S, T, {uu*vv});                
    -- N(u^2,v) = sum_c N_c(uv) * u*(u^c - u^(2p-c)) / (1 - u^(2p))  
    Nuv := sum for c from 1 to p-1 list
        toS(Ncc c) * (uu^(1+c) - uu^(2*p+1-c)) * inv1u(uu, 2*p, N-1);

    FrS := (q, f) -> (map(S, S, {uu^q, vv^q})) f;   -- Frobenius on S: u -> u^q, v -> v^q

     -- STEP 5: Compute G(u^2, v)
    sum for r from 0 to logN-1 list (
        q := p^r;
        hq(uu^2*vv, q, n) * hq(vv, q, n)  -- h^(q)(u^2 v) * h^(q)(v) at z = 1
        * (1-uu^2) * inv1u(uu, 2*q, N-1)  -- = 1/(1 + u^2 + ... + u^(2(q-1)))
        * FrS(q, Nuv)))                   -- F^q(N)




--------------------------------------------------------------------------
---Cohomology of line bundles on the incidence correspondence----------------
------------------------------------------------------------------------------



--This function is used to compute the dual function on the ring of characters
--Input: an integer n or a Laurent polynomial ring R = ZZ[x_1,...,x_n,x_1^(-1),...,x_n^(-1)]
--Output: Either the identity ZZ -> ZZ or the map R -> defined by x_i -> x_i^(-1)
dualL = (nR) -> (
    ---Taking duals does not change the dimension of a vector space
    if instance(nR, ZZ) then return map(ZZ,ZZ);
    ---Taking duals changes the character by replacing x_i with x_i^(-1)
    vars1 := gens nR;
    return map(nR, nR, for i from 0 to #vars1-1 list vars1#i^(-1))
    )

--This function is used to compute the determinant character on the ring of characters
--Input: an integer n or a Laurent polynomial ring R = ZZ[x_1,...,x_n,x_1^(-1),...,x_n^(-1)]
--Output: Either the identity ZZ -> ZZ or the map R -> defined by x_i -> x_i^(-1)
det1 = (nR) -> (
    --If nR is an integer then we want the dimension of the determinant representation which is 1
    if instance(nR, ZZ) then return 1;
    --If nR is a Laurent polynomial ring, then we want the character for the determinant representation
    --which is the product of variables
    return product gens nR;
    )
    

--User function
--Input: List of 5 integers l, first entry is the cohomological degree i, second entry is a prime p
--third entry is an integer a, fourth entry is an integer b (These entries correspond to the
--sheaf line bundle j^*(O(a) \boxtimes O(b)), and the fifth entry is a positive integer which is the number of variables in the
--character ring (or the dimension of vector space defining the partial flag variety)
--Optional Inputs: Laurent polynomial ring R = ZZ[x_1..x_n, x_1^{-1}..x_n^{-1}] (ring of characters)
--and FindCharacter boolean value defaulted to false
--Output: If FindCharacter is false and a laurent polynomial ring R is not inputted, then the dimension of the cohomology
--group H^i(j^*(O(a) \boxtimes O(b))) where j is the inclusion of the incidence correspondence
--j: X \to P(V)\times P(V^*) over a field of characteristic p
--If FindCharacter is true then the character for this cohomology group is outputted instead
--If R is inputted, then the character is over this ring
incidenceCohomology = method(Options => {FindCharacter => false})


incidenceCohomology(List) := opts -> L -> (
    if #L != 5 then error "expected {i,p,a,b,n}";
    R := L#4;
    checkCohomologyData(L,R,false);
    if opts.FindCharacter and instance(R,ZZ) then (
        x := symbol x;
        R = ZZ[x_1..x_R,Inverses=>true,MonomialOrder=>Lex];
        );
    checkLaurent R;
    incidenceCohomology2(L#0,L#1,L#2,L#3,R)
    )

incidenceCohomology(List,PolynomialRing) := opts -> (L,R) -> (
    checkExplicitAmbient(L,R);
    checkCohomologyData(L,R,false);
    checkLaurent R;
    incidenceCohomology2(L#0,L#1,L#2,L#3,R)
    )



--This is an auxiliary function used to run the recursion to calculate the cohomology of line bundles on the incidence correspondence
--The inputs and outputs are as described for incidenceCohomology with the exception that nR can be either n or R as described there
incidenceCohomology2 = (i,p,a,b,nR) ->(
    --initialize n to the number of variables of nR or to nR.
    n:=0;
    if instance(nR, ZZ) then n=nR else n= #(gens nR);
    if i < 0 or i > 2*n-3 then return if instance(nR,ZZ) then 0 else 0_nR;
    --Check if in range when always 0
    if ((((-n+2) <= a)and(a<=-1))or(((-n+2)<=b)and(b<=-1))) then(return 0);
    --f is the dual map for characters or the identity if only returning dimension
    f:=dualL(nR);
    --We can use symmetry to assume that a>=b
    if (b>a) then(
	return f(incidenceCohomology2(i,p,b,a,nR)));
    --Use Serre duality and symmetry to reduce to case a>=0 and a>=-b-n+1    
    if ((a+b)<(-n+1)) then(
	return (incidenceCohomology2((2*n-3-i), p, (-n+1-b), (-n+1-a), nR)));
    --Apply Kempf Vanishing in case the weights are dominant
    if (b>=0) then(
	if (i != 0)then return 0;
	--Global sections (i==0) is given by the Schur functor $_(a,0,...,0,-b)
	return (hqd(0,a,nR)*(f(hqd(0,b,nR)))-hqd(0,(a-1),nR)*(f(hqd(0,(b-1), nR))))
	);
    --We are now in the case b<=-n+1 and a>=-b-n+1, which are determined by the cohomology
    --of D^dOmega(e) computed by recursiveDividedCohomology
    if (b<=(-n+1)) then (
	if ((i!= (n-1))and (i!=n-2)) then return 0
	else return (det1(nR)*recursiveDividedCohomology2((i-n+2),p,(-b-n+1),(a-1),nR)))
    )




-- p: prime characteristic
-- d: the divided power of the cotangent sheaf on projective space
-- n: dimension of the projective space (i ranges over 0..n)
-- lo, hi: range of twists e
--
cohomologyTableDividedPowers = (p,d,n,lo,hi) -> (
    if not all({p,d,n,lo,hi}, a -> instance(a,ZZ)) then error "expected integer parameters";
    checkCharacteristic p;
    checkAmbient n;
    if d < 0 then error "expected divided power d >= 0";
    if lo > hi then error "expected lo <= hi";
    cohomology := dividedCohomologyComputer(p,n);
    new CohomologyTally from flatten for i from 0 to n-1 list (
        for e from lo-i to hi-i list (
            v := cohomology(i,d,e);
            if v == 0 then continue;
            ((i,e),v)
            )
        )
    )



-----------------------------------------------------------
-----------------------------------------------------------
--Documentation
-----------------------------------------------------------
-----------------------------------------------------------



beginDocumentation()
doc ///
  Key
   IncidenceCorrespondenceCohomology
  Headline
     Cohomology on the incidence correspondence, bundles of principal parts, Han-Monsky multiplication, and Lefschetz properties
  Description
   Text
      This package computes the sheaf cohomology of line bundles on the incidence correspondence,
      the torus equivariant splitting type of the bundles of principal parts for $\mathcal{O}(d)$ on $\mathbb{P}^1$,
      the multiplication in the graded Green-Han-Monsky representation ring, and checks the Weak and Strong Lefschetz properties.
   Text
      This Macaulay2 package implements algorithms based on the theoretical results from the following papers.
      We use the labels [KMRR-J], [KMRR-L], and [KMRR-C] throughout the documentation.
   Text
      @UL{{"[KMRR-J] Annet Kyomuhangi, Emanuela Marangone, Claudiu Raicu, and Ethan Reed, ",
          EM "The splitting type of jet bundles on the projective line, ",
          HREF("https://arxiv.org/abs/2611.08979"), ", 2026."},
          {"[KMRR-L] Annet Kyomuhangi, Emanuela Marangone, Claudiu Raicu, and Ethan Reed, ",
          EM "Lefschetz properties for monomial complete intersections, ",
          HREF("https://arxiv.org/abs/2609.09534"), ", 2026."},
          {"[KMRR-C] Annet Kyomuhangi, Emanuela Marangone, Claudiu Raicu, and Ethan Reed, ",
          EM "Cohomology characters on the incidence correspondence, ",
          HREF("https://arxiv.org/abs/2609.01371"), ", 2026."}}@
   Text
      Notation:

      We denote by $\Omega$ the cotangent bundle on $\mathbb{P}^{n-1}$, and by $\mathcal{R}=\Omega(1)$ the universal rank $(n-1)$ subsheaf. Thus $D^d\mathcal{R}(e)=D^d\Omega(d+e)$.

      We denote the incidence correspondence by $X$. Each line bundle on $X$ is the restriction of a line bundle on $\mathbb{P}\times\mathbb{P}^\vee$: we write $\mathcal{O}_X(a,b)$ for the restriction of $\mathcal{O}_{\mathbb{P}}(a)\boxtimes\mathcal{O}_{\mathbb{P}^\vee}(b)$.

      In the cohomology functions, n is the dimension of the vector space defining projective space, so the projective space has dimension n-1.
      
 Subnodes
    splittingFdr
    splittingPrincipalParts
    Multidegree
    hanMonsky
    hasWLP
    HmMethods
    monomialCIsWithoutWLP
    hasSLP
    GorensteinAlg
    MonomialAlg
    recursiveDividedCohomology
    nimDividedCohomology
    incidenceCohomology
    verlindeCohomology
    cohomologyTableDividedPowers
    FindCharacter
///


------------------------------------------------------------------------------------------
--- Splitting type---------------------------------------------------------------------
---------------------------------------------------------------------------------------------
    
doc///
  Key
   splittingFdr
   (splittingFdr,ZZ,ZZ,ZZ)
  Headline
   Computes the torus equivariant splitting type of the bundles $\mathcal{F}^d_r$
  Usage
   L = splittingFdr(p,d,r)
  Inputs
   p: ZZ
     prime or zero, characteristic of the field
   d: ZZ
     non-negative divided power index
   r: ZZ
     non-negative order of the defining map
  Outputs
   L: List
     list which gives the splitting type as a direct sum of line bundles for $\mathcal{F}^d_r$ in characteristic p.
     By default, only the twists appear in the list, but if Multidegree is set to true then it returns a list of lists of three integers: the first is the twist while the second and third are the torus weights
 
  Description
   Text
     This function computes the splitting type as a direct sum of line bundles for  $\mathcal{F}^d_r$ over a field of characteristic p using Theorem 3.1 of [KMRR-J].
    
     The bundle $\mathcal{F}^d_r$ is the kernel of the map $D^dU\otimes\mathcal{O}\longrightarrow D^{d-r}U\otimes\mathcal{O}(r)$ on $\mathbb{P}^1$ induced by comultiplication. We interpret $D^{d-r}U=0$ when r>d.

     The user inputs p, which is zero or a prime, and the non-negative integers d and r. In particular, r=0 gives the zero bundle, and r>d gives the trivial bundle with fiber $D^dU$.
     
     The output is a list whose entries are either integers if Multidegree is false, or lists of three integers if Multidegree is true. 
     When Multidegree is false, the integers in the list are the twists for the line bundles occurring in the decomposition. When Multidegree is true, for each element of the list, the first entry is the corresponding twist for the line bundle, and the second and third entries are the torus weights arising upon choosing coordinates for $\mathbb{P}^1$. Thus an entry {t,u,v} represents $L_{u,v}\otimes\mathcal{O}(t)$.
   Example
     p = 5;
     d = 8; r = 6;
     splittingFdr(p,d,r)
    
   Text
     We compute the same example but now we also see the multidegrees.   
   Example
     p = 5;
     d = 8; r= 6;
     splittingFdr(p,d,r, Multidegree=>true)
   Example
     p = 0;
     d = 8; r= 6;
     splittingFdr(p,d,r, Multidegree=>true)
    
///

doc///
  Key
   splittingPrincipalParts
   (splittingPrincipalParts,ZZ,ZZ,ZZ)
  Headline
   Computes the torus equivariant splitting type of the bundle of principal parts on $\mathbb{P}^1$ 
  Usage
   L = splittingPrincipalParts(p,m,k)
  Inputs
   p: ZZ
     prime or zero, characteristic of the field
   m: ZZ
     twist of line bundle
   k: ZZ
     non-negative order of principal parts
  Outputs
   L: List
     list which gives the splitting type as a direct sum of line bundles for the k-th bundle of principal parts $\mathcal{P}^k(\mathcal{O}(m))$ on $\mathbb{P}^1$ in characteristic p.
     By default, only the twists appear in the list, but if Multidegree is set to true then it returns a list of lists of three integers the first being the twist and the second and third being torus weights
 
  Description
   Text
     This function computes the splitting type as a direct sum of line bundles of the k-th bundle of principal parts for $\mathcal{O}(m)$ on $\mathbb{P}^1$ over a field of characteristic p using Theorems 1.1, 1.2, and 4.1 of [KMRR-J].
     
     The user inputs p, which is zero or a prime, an arbitrary integer m, and a non-negative integer k. 
     
     The output is a list whose entries are either integers if Multidegree is false, or lists of three integers if Multidegree is true. When Multidegree is false, the integers in the list are the twists for the line bundles occurring in the decomposition.
     When Multidegree is true, for each element of the list, the first entry is the corresponding twist for the line bundle, and the second and third entries are the torus weights arising upon choosing coordinates for $\mathbb{P}^1$. Thus an entry {t,u,v} represents $L_{u,v}\otimes\mathcal{O}(t)$.  
   Example
     p = 5;
     m = 10; k = 7;
     splittingPrincipalParts(p,m,k)
   Example
     p = 0;
     m = 10; k = 7;
     splittingPrincipalParts(p,m,k)
    
   Text
     We compute the same example but now we also compute the multidegrees.  
   Example
     p = 5;
     m = 10; k = 7;
     splittingPrincipalParts(p,m,k, Multidegree=>true)
   Text
     We can also compute principal parts of a negatively twisted line bundle. For first principal parts, divisibility of m by p determines the splitting, as in Example 1.4 of [KMRR-J].
   Example
     splittingPrincipalParts(3,-6,1)
     splittingPrincipalParts(0,-6,1)
   Text
     Example 1.5 of [KMRR-J] gives another comparison with characteristic zero.
   Example
     splittingPrincipalParts(3,6,4)
     splittingPrincipalParts(0,6,4)
    
///

doc ///
 Key
  Multidegree
  [splittingFdr, Multidegree]
  [splittingPrincipalParts, Multidegree]
 Headline
  an option to compute the multidegrees arising from a torus action on $\mathbb{P}^1$
 Description
    Text
       The default value is false. When defined to be true, the function will output the multidegrees in addition to the twist of line bundles occurring in the decomposition.

 SeeAlso
  splittingFdr
  splittingPrincipalParts

///


----------------------------------------------------------------------------------------------------------------------
------ Green-Han-Monsky multiplication and Lefschetz Property------------------------------------------------------------------
---------------------------------------------------------------------------------------------------------------------



doc ///
 Key
   hanMonsky
   (hanMonsky,ZZ,List)
 Headline
     Computes the multiplication in the graded Green-Han-Monsky representation ring
 Usage
   HM = hanMonsky(p, L)
 Inputs
   p: ZZ
     prime or zero, characteristic of the field
   L: List
     list of positive integers $a_1,...,a_n$

 Outputs
   HM: HashTable
       Hash Table representing the product  $\delta_{a_1}*\delta_{a_2}*....*\delta_{a_n}$: 
       each pair on the Hash Table is of the form {c => $f(q)$} where $f(q)$ is a polynomial in ZZ[q] with non-negative coefficients such that $b$ $q^j$ is a term in $f(q)$ if and only if $\delta_c(-j)$ is a summand with multiplicity b in  $\delta_{a_1}*\delta_{a_2}*....*\delta_{a_n}$ 
     
 Description
   Text
     Computes the Green-Han-Monsky multiplication $\delta_{a_1}*\delta_{a_2}*....*\delta_{a_n}$, where $\delta_a=k[T]/(T^a)$. The variable q in the output records grading shifts. See Section 3 of [KMRR-C] and Section 6 of [KMRR-L].
   Example
     p = 5;
     L = {3,7,8};
     hanMonsky(p, L)
   Example
     p = 0;
     L = {3,7,8};
     hanMonsky(p, L)
   Text
     The following example illustrates both the grading and dependence on the characteristic. In characteristic 2 the product is $\delta_2\oplus\delta_2(-1)$, while in characteristic zero it is $\delta_3\oplus\delta_1(-1)$.
   Example
     hanMonsky(2,{2,2})
     hanMonsky(0,{2,2})

///


doc ///
 Key
   hasWLP
   (hasWLP,ZZ,List)
   (hasWLP,PolynomialRing,Ideal)
 Headline
    Checks whether a graded Artinian algebra has the Weak Lefschetz Property (WLP)
 Usage
   hasWLP(p,L)
   hasWLP(R,I)
 Inputs
   p: ZZ
     prime or zero, characteristic of the field
   L: List
     list of positive exponents $a_1,...,a_n$
   R: PolynomialRing
   I: Ideal 
     ideal of R, such that R/I is Artinian
 Outputs
   :Boolean
     whether the monomial complete intersection $A=k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n})$, where k is a field of characteristic p, has the Weak Lefschetz property (hasWLP(p,L)).
     whether the graded Artinian algebra A=R/I has the Weak Lefschetz Property (hasWLP(R,I)).
 Description
   Text
     hasWLP(p,L) checks if the monomial complete intersection $A=k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n})$, where k is a field of characteristic p has the Weak Lefschetz property. 
     For p=2 this method uses Theorem 1.4 of [KMRR-L]. For p>2 it uses Theorem 1.2 of [KMRR-L]. In characteristic zero the answer is always true.
   Example
     hasWLP(3,{6,6,6})
   Example
     hasWLP(3,{6,6,6,2})
   Example
     hasWLP(3,{6,6,6,2,2})
   Text 
    The option HmMethods verifies the WLP using multiplication in the Green-Han-Monsky ring. This gives an alternative to the numerical criteria.
   Example
     p = 3;
     L = {3,3,3};
     hasWLP(p, L, HmMethods=>true) 
   Example
     p = 3;
     L = {4,5,7};
     hasWLP(p, L, HmMethods=>true)
     
   Text
     hasWLP(R,I) checks whether the standard graded Artinian algebra R/I has the Weak Lefschetz property. The ideal I must be homogeneous and R must be a standard graded polynomial ring over a field.
   Example
     R=QQ[x,y,z];
     I=ideal(x^3, y^3, z^3, x*y*z);
     hasWLP(R,I)
   Example
     R=QQ[x,y,z];
     I=ideal(x*z, x*y, z^3,y^3,x^4+6*y^2*z^2);
     hasWLP(R,I)
   
   Text
     The option GorensteinAlg allows simplifying the computation when R/I is Gorenstein, while MonomialAlg addresses the case when I is monomial. 
   Example 
     R=QQ[x,y,z];
     I=ideal(x^9,y^9,z^9,x^3*y^3*z^3);
     hasWLP(R,I, MonomialAlg => true)
   Example
     R=ZZ/7[x,y,z];
      I=ideal(x*z, x*y, z^3,y^3,x^4+6*y^2*z^2);--Gorenstein
     hasWLP(R,I,GorensteinAlg => true)
   Example
     R=ZZ/17[x,y,z];
     I=ideal(3*x^4+y^4,z*y^3, x^5-z^5);--Gorenstein 
     hasWLP(R,I,GorensteinAlg => true)

   Text
     Over a finite field hasWLP(R,I) only guarantees the WLP in a field extension, as in the following example where the WLP does not hold over ZZ/2.
   Example
     R = ZZ/2[x,y];
     I = ideal(x^2*y+x*y^2)+(ideal(x,y))^4;
     hasWLP(R,I)
     apply({x,y,x+y}, l -> degree(R/ideal(I,l)))
     hilbertFunction(2,R/I)
   Text 
     For monomial ideals, the sum of the variables tests WLP over every base field. Thus hasWLP(p,L), hasWLP(R,I,MonomialAlg=>true), and the automatic monomial case do not require a field extension

 Caveat
   For hasWLP(R,I) over an infinite field k, the result tests WLP over k. Over a finite field, a true result guarantees WLP after extending the field, but need not give a Lefschetz element over k itself. A false result rules out WLP even after extending the field. The same interpretation applies with GorensteinAlg=>true.



///


doc /// 
 Key
  monomialCIsWithoutWLP
  (monomialCIsWithoutWLP, ZZ, ZZ, ZZ)
 Headline
  Lists all the monomial complete intersections of socle degree s and height n that fail the Weak Lefschetz Property 
 Usage
   L= monomialCIsWithoutWLP(p,n,s)
 Inputs
   p: ZZ
     prime or zero, characteristic of the field
   n: ZZ
     positive number of variables
   s: ZZ
    non-negative socle degree
 Outputs
   L: List
     list of  n-tuples ($a_1,....,a_n$) such that $a_1+.......+a_n-n=s$ and $2\leq a_1\leq ....\leq a_n$ for which $k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n})$ does not have the WLP in characteristic p
 Description
    Text
       This method lists all the n-tuples $(a_1,....,a_n)$, up to order, such that $a_1+.......+a_n-n=s$  and  $k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n})$ fails the WLP with characteristic p.
  Example
     p = 5;
     s = 10;
     n = 4;
     L = monomialCIsWithoutWLP(p,n,s)
  Text 
    The option HmMethods verifies the WLP using multiplication in the Green-Han-Monsky ring.       
 SeeAlso
    hasWLP
///


doc ///
 Key
   hasSLP
   (hasSLP,ZZ,List)
 Headline
    Checks whether a monomial complete intersection over a field of characteristic p has the Strong Lefschetz Property (SLP) 
 Usage
   hasSLP(p,L)
 Inputs
   p: ZZ
     prime or zero, characteristic of the field
   L: List
     list of positive exponents $a_1,...,a_n$
 Outputs
   :Boolean
     whether the monomial complete intersection $A=k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n})$, where k is a field of characteristic p, has the Strong Lefschetz property.     
 Description
   Text
     Checks if the monomial complete intersection $A=k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n})$, where k is a field of characteristic p has the Strong Lefschetz property using Theorems 6.8, 6.9, and 6.10 of [KMRR-L]. In characteristic zero the answer is always true.
   Example
     p = 3;
     L = {4,5,7}
     hasSLP(p, L)
   Example
     p = 13;
     L = {3,3,19}
     hasSLP(p, L)
   Text
     WLP and SLP need not agree in positive characteristic. In the following example WLP holds but SLP fails.
   Example
     hasWLP(3,{2,2,2})
     hasSLP(3,{2,2,2})
     hasSLP(0,{2,2,2})

///






doc ///
 Key
  HmMethods
  [hasWLP, HmMethods]
  [monomialCIsWithoutWLP, HmMethods]
 Headline
  an option to check WLP using graded Green-Han-Monsky multiplication
 Description
    Text
       The default value is false. When defined to be true, hasWLP(p,L) computes the minimal grading shift for each Jordan block length in the product of the factors $\delta_{a_i}$. This gives an alternative check of WLP for the monomial complete intersection with exponent list L.
 SeeAlso
  hasWLP
  monomialCIsWithoutWLP
  hanMonsky
///

doc /// 
 Key
  GorensteinAlg
  [hasWLP,GorensteinAlg]
 Headline
   an option to check the WLP for Gorenstein algebras
 Description
    Text
       The default value is false. When defined to be true, the function hasWLP(R,I) assumes R/I Gorenstein. 
 SeeAlso 
   hasWLP
  

///

doc /// 
 Key
  MonomialAlg
  [hasWLP,MonomialAlg]
 Headline
   an option to check the WLP for a monomial quotient
 Description
    Text
       The default value is false.  When true, it assumes I is monomial. In this case is enough to check the WLP on the sum of the variables.
 SeeAlso 
   hasWLP
  

///




---------------------------------------------------------------------------------------
-- recursiveDividedCohomology nimDividedCohomology
-------------------------------------------------------------------------------------


  
doc ///
 Key
  recursiveDividedCohomology 
  (recursiveDividedCohomology,List)
  (recursiveDividedCohomology, List, PolynomialRing)
 Headline
  Computes dimension or character of sheaf cohomology of twists of divided powers of the cotangent sheaf on projective space
 Usage
  C = recursiveDividedCohomology(L)
  C = recursiveDividedCohomology(L, R)
 Inputs
  L: List
   List {i,p,d,e,n}, where i is the cohomological degree, p is zero or a prime, d is a non-negative divided power, e is an arbitrary integer twist, and n-1 is the dimension of projective space. With an explicit character ring R, use {i,p,d,e}.
  R: PolynomialRing
   Ambient ring for the character of the cohomology group. Use a Laurent polynomial ring when negative weights occur.
 Outputs
  C: Thing
   Dimension of the cohomology group, or its character as a RingElement
 Description
  Text
    recursiveDividedCohomology({i,p,d,e,n}) computes the dimension of $H^i(\mathbb{P}^{n-1}, D^d \mathcal{R}(e))$, where $D^d \mathcal{R}$ is the d-th divided power of the universal rank (n-1) subsheaf $\mathcal{R}$.
    
    The underlying characteristic is p, prime or zero. Cohomology can occur only in degrees 0, 1, and n-1. The recursion uses Theorem 1.5 of [KMRR-C], and the remaining degrees are treated by the formulas in Section 2.3 of that paper. 
  Example
    i = 1; p = 3; d = 7; e = 6; n = 3;
    recursiveDividedCohomology({i,p,d,e,n})
  Example
    i = 1; p = 0; d = 7; e = 6; n = 3;
    recursiveDividedCohomology({i,p,d,e,n})
  Text
    We could instead ask for the character rather than just the dimension, setting the option FindCharacter to be true.
  Example
   i = 1; p = 3; d = 7; e = 6; n = 3;
   recursiveDividedCohomology({i,p,d,e,n}, FindCharacter => true)
  Example
   i = 1; p = 0; d = 5; e = 3; n = 3;
   recursiveDividedCohomology({i,p,d,e,n}, FindCharacter => true)
  Text
   Additional input of a polynomial ring allows the user to control the ambient ring of the character.
  Example
   i = 1; p = 3; d = 7; e = 6; R = ZZ[x_1..x_3];
   recursiveDividedCohomology({i,p,d,e},R)
  Text
   For n=2 the bundle $\mathcal{R}$ is $\det(V)\otimes\mathcal{O}(-1)$.
  Example
   R = ZZ[x_1,x_2];
   recursiveDividedCohomology({0,3,1,1},R)
  Text
   Negative twists can produce top cohomology, in which case we use a Laurent polynomial ring to compute the character.
  Example
   R = ZZ[x_1..x_3, Inverses=>true, MonomialOrder=>Lex];
   recursiveDividedCohomology({2,3,1,-4},R)
         
///




  
doc///
 Key
  nimDividedCohomology
  (nimDividedCohomology, ZZ, ZZ, ZZ, ZZ)
  (nimDividedCohomology, ZZ, ZZ, ZZ, PolynomialRing)
 Headline
  Computes the dimension or character of sheaf cohomology of twists of divided powers of the cotangent sheaf on projective space, in characteristic 2
 Usage
  C = nimDividedCohomology(i,d,e,n)
  C = nimDividedCohomology(i,d,e,R)
 Inputs
  i:ZZ
   cohomological degree
  d: ZZ
   non-negative divided power of the cotangent sheaf
  e: ZZ
   integer twist of the sheaf
  n: ZZ
   dimension of projective space + 1, with n>=2
  R: PolynomialRing
   ambient ring for the character, with n variables over ZZ; use a Laurent polynomial ring when negative weights occur
 Outputs
  C: Thing
   dimension of the cohomology group H^i(P^{n-1}, D^d Omega(d+e)), or its character as a RingElement
 Description
  Text
   This function computes in characteristic 2 the sheaf cohomology of twists of divided powers of the cotangent sheaf on projective space $H^i(\mathbb{P}^{n-1}, D^d \mathcal{R}(e))$, where $D^d \mathcal{R}$ is the d-th divided power of the universal rank (n-1) subsheaf $\mathcal{R}$. It uses the formula involving Nim symmetric polynomials in Theorem 1.4 of [KMRR-C], together with the symmetry and boundary formulas in Section 2.3.
  Example
   i = 1; d = 5; e = 4; n = 3;
   nimDividedCohomology(i,d,e,n)
  Text
   This function can also output the character instead of just the dimension, setting the option FindCharacter to be true.
  Example
   i = 1; d = 5; e = 4; n = 3;
   nimDividedCohomology(i,d,e,n, FindCharacter => true)
  Text
   This function allows the user to control the ambient ring of the character, using the ambient ring R as the fourth input instead of n.
  Example
   i = 1; d = 5; e = 4; R = ZZ[x_1..x_3];
   nimDividedCohomology(i,d,e,R)
  Text
   We recover Example 1.6 of [KMRR-C], and compare the Nim formula with the recursive formula and with the characteristic zero case.
  Example
   nimDividedCohomology(1,3,2,5)
   recursiveDividedCohomology({1,2,3,2,5})
   recursiveDividedCohomology({1,0,3,2,5})
///



doc ///
 Key
  cohomologyTableDividedPowers 
 Headline
  Computes the cohomology table of dimensions of sheaf cohomology of twists of divided powers of the cotangent sheaf on projective space within a specified range
 Usage
  C = cohomologyTableDividedPowers(p, d, n, lo, hi)
 Inputs
  p: ZZ
   p is the characteristic of the field (prime or 0)
  d: ZZ
   d is the non-negative divided power
  n: ZZ
   n is the dimension of projective space + 1
  lo: ZZ
   lo is the first displayed column index
  hi: ZZ
   hi is the last displayed column index, with $hi\geq lo$
 Outputs
  C: CohomologyTally
   table of cohomology dimensions
 Description
  Text
    cohomologyTableDividedPowers(p,d,n,lo,hi) computes the CohomologyTally of all $H^i(\mathbb{P}^{n-1}, D^d \mathcal{R}(e-i))$, where $D^d \mathcal{R}$ is the d-th divided power of the universal rank (n-1) subsheaf $\mathcal{R}$.
    This is done for all $0\leq i\leq n-1$ and all $lo\leq e\leq hi$.
    The underlying characteristic of the field is p (prime or 0).
    In the table, the rows are indexed by the cohomological index i and the columns are indexed by e, where e-i is the twist of the line bundle.
  Example
    cohomologyTableDividedPowers(3,3,5,-3,10)
  Text
    In the case d = 0, this produces the cohomology table for the structure sheaf.
    In displayed column $e\geq 0$, the dimension of the polynomial ring in n variables in degree e appears in row 0.
    In displayed column $e<0$, the dimension of the polynomial ring in degree -e-1 appears in row n-1, whose actual twist is e-(n-1).
  Example
    cohomologyTableDividedPowers(3,0,5,-6,5)
///

doc ///
 Key
  incidenceCohomology 
  (incidenceCohomology,List)
  (incidenceCohomology, List, PolynomialRing)
 Headline
  Computes dimension or character of sheaf cohomology of line bundles on the incidence correspondence
 Usage
  C = incidenceCohomology(L)
  C = incidenceCohomology(L, R)
 Inputs
  L: List
   List {i,p,a,b,n}, where i is the cohomological degree, p is zero or a prime, and the pair of integers (a,b) indicates the line bundle $\mathcal{O}_X(a,b)$ on the incidence correspondence $X\subseteq \mathbb{P}\times \mathbb{P}^\vee$, and $n-1$ is the dimension of $\mathbb{P}$, with n>=2. With an explicit character ring R, use {i,p,a,b}.
  R: PolynomialRing
   Laurent polynomial ring, ambient ring for the character of the cohomology group, i.e. ZZ[x_1..x_n,x_1^{-1}..x_n^{-1}] where n-1 is the dimension of projective space
 Outputs
  C: Thing
   dimension of the cohomology group, or its character as a RingElement
 Description
  Text
    This function computes the sheaf cohomology  $H^i(X, \mathcal{O}_X(a,b))$, of the line bundle $\mathcal{O}_X(a,b)$ on the incidence correspondence $X$.
    The underlying characteristic of the field is p, prime or zero. The calculation uses the reduction to divided powers in equation (2.6) of [KMRR-C], together with duality and the recursive character formula of Theorem 1.5.
  Example
    i = 0; p = 0; a = 7; b = 6; n = 3;
    incidenceCohomology({i,p,a,b,n})
  Example
    i = 1; p = 3; a = 6; b = -8; n = 3;
    incidenceCohomology({i,p,a,b,n})
  Example
    i = 1; p = 0; a = 6; b = -8; n = 3;
    incidenceCohomology({i,p,a,b,n}) 
  Text
    We could instead ask for the character rather than just the dimension, setting the option FindCharacter to be true.
  Example
   i = 3; p = 0; a = -2; b = -6; n = 3;
   incidenceCohomology({i,p,a,b,n}, FindCharacter => true)
  Example
   i = 1; p = 3; a = 6; b = -8; n = 3;
   incidenceCohomology({i,p,a,b,n}, FindCharacter => true)
  Text
   Additional input of a polynomial ring allows the user to control the ambient ring of the character.
  Example
   i = 2; p = 3; a = 7; b = -10; R = ZZ[x_1..x_3, Inverses=>true, MonomialOrder=>Lex];
   incidenceCohomology({i,p,a,b},R)
  Text
   The comparison with divided powers includes a determinant factor in the character (equation (2.6) of [KMRR-C]).
  Example
   R = ZZ[x_1..x_3, Inverses=>true, MonomialOrder=>Lex];
   incidenceCohomology({2,3,6,-8},R) == (product gens R)*recursiveDividedCohomology({1,3,6,5},R)
         
///


doc ///
 Key
  verlindeCohomology
 Headline
  Computes a generating function for dim $H^1(P^{n-1}, D^d \mathcal{R}(e))$ in characteristic p
 Usage
  G = verlindeCohomology(n, p, logN)
 Inputs
  n: ZZ
   dimension of projective space + 1, with n>=2
  p: ZZ
   positive prime characteristic
  logN: ZZ
   truncation exponent, logN >= 1, N = p^logN
 Outputs
  G: RingElement
   the series G(u^2,v) of Theorem 1.3 [KMRR-C], truncated mod (u^N, v^N)
 Description
  Text
   The coefficient of $u^{2d}v^{d+e}$ is $\dim H^1(\mathbb{P}^{n-1}, D^d\mathcal{R}(e))$,
   for $0\leq d<N/2$ and $-1\leq e<N-d$.  The computation is based on the multiplication in the Verlinde algebras at levels p-2 and 2p-2, as in Theorem 1.3 and Section 5 of [KMRR-C].
  Example
   G = verlindeCohomology(3,3,2)

  Text
   We extract a coefficient of $x^{2d}y^{e+d}$ and compare it with a direct cohomology computation for $\dim H^1(\mathbb{P}^{n-1}, D^d\mathcal{R}(e))$.
  Example
   Q = ambient ring G;
   coefficient(Q_0^8*Q_1^6,lift(G,Q))
   recursiveDividedCohomology({1,3,4,2,3})
 SeeAlso 
  recursiveDividedCohomology

///



doc /// 
 Key
  FindCharacter
  [recursiveDividedCohomology, FindCharacter]
  [nimDividedCohomology, FindCharacter]
  [incidenceCohomology, FindCharacter]
  
 Headline
   an option to compute the character instead of the dimension
 Description
    Text
      The default value is false.  When defined to be true, the function will output the character instead of the dimension for the cohomology.
 SeeAlso 
  recursiveDividedCohomology
  nimDividedCohomology
  incidenceCohomology
  

///




-- Tests

TEST /// -- Test 0
    debug(IncidenceCorrespondenceCohomology)
    R=ZZ/5[x,y, Degrees=>{{1,-1,0},{1,0,-1}}]
    assert((tally degrees Hom(gradedFdr(R,4,3),R))-(tally splittingFdr(5,4,3, Multidegree=>true))==0)
///

TEST /// -- Test 1
    debug(IncidenceCorrespondenceCohomology)
    R=ZZ/3[x,y, Degrees=>{{1,-1,0},{1,0,-1}}]
    assert((tally degrees Hom(gradedFdr(R,5,6),R))-(tally splittingFdr(3,5,6, Multidegree=>true))==0)
///

TEST /// -- Test 2
    debug(IncidenceCorrespondenceCohomology)
    R=ZZ/3[x,y, Degrees=>{{1,-1,0},{1,0,-1}}]
    assert((tally degrees Hom(gradedFdr(R,15,6),R))-(tally splittingFdr(3,15,6, Multidegree=>true))==0)
///

TEST /// -- Test 3
    debug(IncidenceCorrespondenceCohomology)
    R=ZZ/3[x,y, Degrees=>{{1,-1,0},{1,0,-1}}]
    assert((tally degrees Hom(gradedFdr(R,13,6),R))-(tally splittingFdr(3,13,6, Multidegree=>true))==0)
///

TEST /// -- Test 4
    debug(IncidenceCorrespondenceCohomology)    
    R=ZZ/3[x,y, Degrees=>{{1,-1,0},{1,0,-1}}]
    assert((tally degrees Hom(gradedFdr(R,7,6),R))-(tally splittingFdr(3,7,6,Multidegree=>true))==0)
///


TEST /// --Test 5
    debug(IncidenceCorrespondenceCohomology)
    R=ZZ/5[x,y]
    assert((tally flatten degrees Hom(Fdr(R,4,3),R))-(tally splittingFdr(5,4,3))==0)
///

TEST /// --Test 6
    debug(IncidenceCorrespondenceCohomology)
    R=ZZ/3[x,y]
    assert((tally flatten degrees Hom(Fdr(R,5,6),R))-(tally splittingFdr(3,5,6))==0)
///

TEST ///  --Test 7
    debug(IncidenceCorrespondenceCohomology)
    R=ZZ/3[x,y]
    assert((tally flatten degrees Hom(Fdr(R,15,6),R))-(tally splittingFdr(3,15,6))==0)
///

TEST /// --Test 8
    debug(IncidenceCorrespondenceCohomology)
    R=ZZ/3[x,y]
    assert((tally flatten degrees Hom(Fdr(R,13,6),R))-(tally splittingFdr(3,13,6))==0)
///

TEST /// --Test 9
    debug(IncidenceCorrespondenceCohomology)
    R=ZZ/3[x,y]
    assert((tally flatten degrees Hom(Fdr(R,7,6),R))-(tally splittingFdr(3,7,6))==0)
///

TEST /// --Test 10
    assert(splittingPrincipalParts(5, 10, 7) == {2, 2, 2, 2, 3, 3, 5, 5})
///

TEST /// --Test 11
    assert(splittingPrincipalParts(5, 10, 7, Multidegree=>true) == {{2, 1, 7}, {2, 2, 6}, {2, 6, 2}, {2, 7, 1}, {3, 3, 4}, {3, 4, 3}, {5, 0, 5}, {5, 5, 0}})
///

----------------------------------------------------------------------------------
--Test for the Green-Han-Monsky multiplication--------------------------------------------
--------------------------------------------------------------------------------

TEST/// -- Test 12
    p = 11;
    L = {3,3,15} 
  assert( hasSLP(p, L)==true and hanMonsky(p, L)=== hanMonsky(0, L))
 
///


TEST/// -- Test 13
  debug(IncidenceCorrespondenceCohomology)
  p = 3;
  L = {5,6};
  H = hanMonsky(p, L);
  assert((H#3 == HMRing_{3} + HMRing_{4}) and (H#6 == HMRing_{2}) and (H#9 == HMRing_{1} + HMRing_{0}) and (#keys H == 3))
///

--------------------------------------------------------------------------------
--Tests for the Lefschetz Properties --------------------------------------------
--------------------------------------------------------------------------------


TEST /// -- Test 14
 p = 3;
 L = {3,3,3}
assert(hasWLP(p, L)==false)
///

TEST /// -- Test 15
 p = 3;
 L = {3,4,6}
assert( hasWLP(p, L, HmMethods =>true)==true)
///


TEST /// -- Test 16
 p = 5;
 L = {3,7,10,35}
 R=(ZZ/p)[x,y,z,w];
 I=ideal(x^3,y^7,z^10,w^35);
 
assert(hasWLP(R,I,MonomialAlg => true)== hasWLP(p, L))
///


TEST /// -- Test 17
     p = 3;
     L = {3,4,6}
 assert( hasSLP(p, L)==false)
///


TEST /// -- Test 18
     p = 11;
     L = {3,3,4,15}
 assert( hasSLP(p, L)==false)
///



TEST /// -- Test 19
 p = 5;
 L = {3,7,10,35}
assert(hasWLP(p, L, HmMethods =>true)== hasWLP(p, L))
///


TEST /// -- Test 20
    p = 5;
    n=3;
    s=15;
    d=(s+1)//2;
    e=s//2;
    ex=exponents recursiveDividedCohomology({1,p,d,e,n}, FindCharacter => true); --list the exponents of the character of H^i(P^{n-1}, D^d Omega(d+e))
    S= for i from 0 to #ex-1 list apply(ex#i, j->j+1); -- this must correspond to n-tuples (a_1,....,a_n) such  k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n}) does not have the WLP
    result= select(S, x -> x#0>1 and x#1>=x#0 and x#2>=x#1);--we restrict to 2<=a_1<= ....<= a_n 
assert(isSubset(monomialCIsWithoutWLP(p,n,s), result) and isSubset(result, monomialCIsWithoutWLP(p,n,s)))
///


TEST /// -- Test 21
    p = 7;
    n=4;
    s=20;
    d=(s+1)//2;
    e=s//2;
    ex=exponents recursiveDividedCohomology({1,p,d,e,n}, FindCharacter => true); --list the exponents of the character of H^i(P^{n-1}, D^d Omega(d+e))
    S= for i from 0 to #ex-1 list apply(ex#i, j->j+1); -- this must correspond to n-tuples (a_1,....,a_n) such  k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n}) does not have the WLP
    result= select(S, x -> x#0>1 and x#1>=x#0 and x#2>=x#1 and x#3>=x#2); --we restrict to 2<=a_1<= ....<= a_n 
assert(isSubset(monomialCIsWithoutWLP(p,n,s), result) and isSubset(result, monomialCIsWithoutWLP(p,n,s)))
///

TEST /// -- Test 22
    p = 3;
    n=4;
    s=23;
    d=(s+1)//2;
    e=s//2;
    ex=exponents recursiveDividedCohomology({1,p,d,e,n}, FindCharacter => true);--list the exponents of the character of H^i(P^{n-1}, D^d Omega(d+e))
    S= for i from 0 to #ex-1 list apply(ex#i, j->j+1); -- this must correspond to n-tuples (a_1,....,a_n) such  k[x_1,...,x_n]/(x_1^{a_1}, …, x_n^{a_n}) does not have the WLP
    result= select(S, x -> x#0>1 and x#1>=x#0 and x#2>=x#1 and x#3>=x#2);--we restrict to 2<=a_1<= ....<= a_n 
assert(isSubset(monomialCIsWithoutWLP(p,n,s), result) and isSubset(result, monomialCIsWithoutWLP(p,n,s)))
///


  TEST /// --Test 23
    p=11;
    L={7,11,14,22};
    R=ZZ/p[x,y,z,w];
    I=ideal(x^(L#0),y^(L#1),z^(L#2),w^(L#3));
 assert( hasWLP(p, L)==hasWLP(R,I))
 ///
 

TEST /// -- Test 24
     p = 13;
     L = {13,13,13};
     R=ZZ/p[x,y,z];
     I=ideal(x^(L#0),y^(L#1),z^(L#2));
 assert( hasWLP(p, L)==hasWLP(R,I,MonomialAlg => false))
///


TEST /// -- Test 25
     R=QQ[x,y,z];
     I=ideal(3*x^4+y^4,z*y^3, x^5-z^5);
 assert( hasWLP(R,I,GorensteinAlg => true)==true)
///


TEST /// -- Test 26
     R=QQ[x,y,z];
     I=ideal(x^9,y^9,z^9,x^3*y^3*z^3);
 assert( hasWLP(R,I)==false)
///

-------------------------------------------------------------------------
-----Test for the cohomology calculation--------------------------------
-----------------------------------------------------------------------

TEST ///-- Test 27
    assert(recursiveDividedCohomology({1,2,6,5,3})==nimDividedCohomology(1,6,5,3))
///

TEST /// -- Test 28
    R=ZZ[x_1..x_3];
    assert(recursiveDividedCohomology({1,2,5,5},R)==nimDividedCohomology(1,5,5,R))
    ///
    
TEST /// --Test 29
-- verlindeCohomology vs recursiveDividedCohomology
  p = 3; n = 3; logN = 3;
  G := verlindeCohomology(n,p,logN);  Q := ambient ring G;  Gl := lift(G, Q);
  scan(0..5, d -> scan(-1..8, e -> if d+e >= 0 then
       assert(coefficient(Q_0^(2*d)*Q_1^(d+e), Gl) == recursiveDividedCohomology({1,p,d,e,n}))))

///
    

TEST /// -- Test 30
    assert(incidenceCohomology({0,3,3,-2,4})==0)
///


TEST /// -- Test 31
    assert(incidenceCohomology({2,3,-11,7,3})==80)
///

TEST /// -- Test 32
G = verlindeCohomology(3,3,2);
Q = ambient ring G;  Gl = lift(G, Q);
assert(coefficient(Q_0^8*Q_1^6, Gl)==recursiveDividedCohomology({1,3,4,2,3}))
///

TEST /// -- Test 33
n=2;e=-5;d=3;p=5;i=1;recursiveDividedCohomology({i,p,d,e,n})
assert(recursiveDividedCohomology({i,p,d,e,n})==7)
///

TEST /// -- Test 34
n=2;e=2;d=3;p=5;i=1;recursiveDividedCohomology({i,p,d,e,n})
assert(recursiveDividedCohomology({i,p,d,e,n})==0)
///

TEST /// -- Test 35
n=2;e=6;d=4;p=5;i=0;recursiveDividedCohomology({i,p,d,e,n})
assert(recursiveDividedCohomology({i,p,d,e,n})==3)
///

TEST /// -- Test 36
n=4;e=-5;d=4;p=5;i=3;recursiveDividedCohomology({i,p,d,e,n})
assert(recursiveDividedCohomology({i,p,d,e,n})==120)
///




TEST /// -- Test 37: Negative twists and characteristic dependence of jet bundles
    assert(splittingPrincipalParts(2,-2,1) == {-4,-2})
    assert(splittingPrincipalParts(3,-2,1) == {-3,-3})
    assert(splittingPrincipalParts(0,-2,1) == {-3,-3})
    assert(splittingPrincipalParts(2,-2,1,Multidegree=>true) == {{-4,1,1},{-2,0,0}})
///

TEST /// -- Test 38
    scan({0,2,3,5}, p -> scan({-1000000,-1,0,1,1000000}, d -> (
        assert(splittingPrincipalParts(p,d,0) == {d});
        assert(splittingPrincipalParts(p,d,0,Multidegree=>true) == {{d,0,0}});
        )))
///

TEST /// -- Test 39
    debug IncidenceCorrespondenceCohomology
    scan({2,3,5}, p -> scan(0..9, k -> (
        q := p^(boundq(p,k));
        scan(-6..6, d -> (
            L := splittingPrincipalParts(p,d,k,Multidegree=>true);
            assert(splittingPrincipalParts(p,d+q,k,Multidegree=>true)
                == apply(L, a -> {a#0+q,a#1,a#2}));
            ));
        )))
///

TEST /// -- Test 40: Rank, determinant degree, and Weyl symmetry of the jet splitting
    scan({2,3,5}, p -> scan(0..10, k -> scan(-7..12, d -> (
        L := splittingPrincipalParts(p,d,k,Multidegree=>true);
        H := new HashTable from apply(L, a -> a#1 => a#2);
        assert(#L == k+1);
        assert(sum(L, a -> a#0) == (k+1)*(d-k));
        assert(sort keys H == toList(0..k));
        assert(all(toList(0..k), i -> H#(H#i) == i));
        assert(all(L, a -> sum a == d));
        ))))
///

TEST /// -- Test 41: Independent descriptions through xi and through F_r^d
    debug IncidenceCorrespondenceCohomology
    scan({0,2,3,5}, p -> scan(-6..10, d -> scan(0..9, k -> (
        assert(sort splittingPrincipalParts(p,d,k)
            == sort splittingPrincipalParts2(p,d,k));
        assert(sort splittingPrincipalParts(p,d,k,Multidegree=>true)
            == sort splittingPrincipalParts2(p,d,k,Multidegree=>true));
        ))))
///

TEST /// -- Test 42
    debug IncidenceCorrespondenceCohomology
    R = ZZ/2[x,y,Degrees=>{{1,-1,0},{1,0,-1}}];
    scan({{6,3},{8,5}}, dr ->
        assert(tally degrees Hom(gradedFdr(R,dr#0,dr#1),R)
            == tally splittingFdr(2,dr#0,dr#1,Multidegree=>true)))
///

TEST /// --Test 43
    debug IncidenceCorrespondenceCohomology
    R = ZZ/3[x,y,Degrees=>{{1,-1,0},{1,0,-1}}];
    assert(tally degrees Hom(gradedFdr(R,8,4),R)
        == tally splittingFdr(3,8,4,Multidegree=>true))
///

TEST /// -- Test 44: Determinant characters on the projective line
    R = ZZ[u,v,Inverses=>true,MonomialOrder=>Lex];
    scan({0,2,3,5}, p -> (
        assert(recursiveDividedCohomology({0,p,1,1},R) == u*v);
        assert(recursiveDividedCohomology({1,p,2,0},R) == u*v);
        assert(recursiveDividedCohomology({1,p,3,-2},R)
            == (u*v)^2*sum(0..3, j -> u^(-j)*v^(-(3-j))));
        ))
///

TEST /// -- Test 45
    R = ZZ[x,y,z,Inverses=>true,MonomialOrder=>Lex];
    expected = ((x+y+z)*(x^(-1)+y^(-1)+z^(-1))-1)*(x*y*z)^(-1);
    scan({0,2,3,5}, p ->
        assert(recursiveDividedCohomology({2,p,1,-4},R) == expected))
///

TEST /// -- Test 46
    debug IncidenceCorrespondenceCohomology
    scan(2..4, n -> (
        R := ZZ[z_1..z_n,Inverses=>true,MonomialOrder=>Lex];
        scan({2,3}, p -> scan(0..4, d -> scan(-1..4, e -> (
            assert(recursiveDividedCohomology({0,p,d,e},R)
                - recursiveDividedCohomology({1,p,d,e},R)
                == hqd(0,d,R)*hqd(0,e,R)-hqd(0,d-1,R)*hqd(0,e+1,R));
            ))));
        ))
///

TEST /// -- Test 47
    R = ZZ[x,y,z,Inverses=>true,MonomialOrder=>Lex];
    ev = map(ZZ,R,{1,1,1});
    scan({2,3}, p -> scan(0..4, d -> scan(-5..5, e -> scan(0..3, i -> (
        C := recursiveDividedCohomology({i,p,d,e},R);
        assert(ev(sub(C,R)) == recursiveDividedCohomology({i,p,d,e,3}));
        )))))
///

TEST /// -- Test 48: Nim formula boundary cases outside H^0 and H^1
    assert(nimDividedCohomology(2,2,1,4) == 0)
    assert(nimDividedCohomology(3,2,1,4) == 0)
    assert(nimDividedCohomology(2,0,-3,3) == 1)
    assert(nimDividedCohomology(1,3,-2,2) == 4)
///

TEST /// -- Test 49: Nim and recursive formulas and the cohomology table
    scan(2..4, n -> scan(0..4, d -> scan(-5..5, e -> scan(0..n, i -> (
        assert(nimDividedCohomology(i,d,e,n)
            == recursiveDividedCohomology({i,2,d,e,n}));
        )))))
///

TEST /// -- Test 50: 
    R = ZZ[u,v,Inverses=>true,MonomialOrder=>Lex];
    assert(nimDividedCohomology(1,3,-2,R)
        == recursiveDividedCohomology({1,2,3,-2},R))
    S = ZZ[x,y,z,Inverses=>true,MonomialOrder=>Lex];
    assert(nimDividedCohomology(2,1,-4,S)
        == recursiveDividedCohomology({2,2,1,-4},S))
///

TEST /// -- Test 51
    debug IncidenceCorrespondenceCohomology
    t = HMRing_0;
    scan({0,2,3,5}, p -> scan({{2,3,4},{3,4,5},{2,2,2,2}}, L -> (
        H := hanMonsky(p,L);
        assert(sum(keys H, c -> H#c*sum(0..c-1, j -> t^j))
            == product(L, a -> sum(0..a-1, j -> t^j)));
        )))
///

TEST /// -- Test 52: Graded Jordan and Green-Han-Monsky multiplication
    debug IncidenceCorrespondenceCohomology
    scan({2,3,5}, p -> (
        kk := ZZ/p;
        R := kk[x_0..x_2];
        L := {2,3,4};
        A := R/ideal apply(3,i -> R_i^(L#i));
        ell := sum gens A;
        H := hanMonsky(p,L);
        scan(0..6, d -> scan(0..6-d, k -> (
            M := (ell^k*basis(d,A))//basis(d+k,A);
            r := rank sub(M,kk);
            predicted := sum(keys H, c -> sum(0..d, j ->
                if j+c>d+k then coefficient(HMRing_0^j,H#c) else 0));
            assert(r == predicted);
            )));
        ))
///

TEST /// -- Test 53
    debug IncidenceCorrespondenceCohomology
    assert(hanMonsky(3,{}) === new HashTable from {1 => 1_HMRing})
    assert(hanMonsky(3,{3,4,7}) === hanMonsky(3,{7,3,4}))
    assert(hanMonsky(2,{2,3,5}) === hanMonsky(2,{5,2,3}))
///

TEST /// -- Test 54
    C = ZZ[z_1..z_3];
    scan({2,3}, p -> (
        S := (ZZ/p)[x_1..x_3];
        d := 4; e := 4;
        H0 := 0_C; H1 := 0_C;
        scan(compositions(3,d+e), w -> (
            A := S/ideal apply(3, j -> S_j^(w#j+1));
            B := basis(d-1,A); D := basis(d,A);
            M := ((sum gens A)*B)//D;
            r := rank sub(M,coefficientRing S);
            H0 = H0+(numcols D-r)*C_w;
            H1 = H1+(numcols B-r)*C_w;
            ));
        assert(H0 == recursiveDividedCohomology({0,p,d,e},C));
        assert(H1 == recursiveDividedCohomology({1,p,d,e},C));
        ))
///

TEST /// -- Test 55
    scan(2..4, n -> scan({{2,3},{3,2}}, pl -> (
        p := pl#0; logN := pl#1; N := p^logN;
        G := verlindeCohomology(n,p,logN);
        Q := ambient ring G; Gl := lift(G,Q);
        scan(0..(N-1)//2, d -> scan(-1..N-1-d, e -> (
            if d+e >= 0 then
                assert(coefficient(Q_0^(2*d)*Q_1^(d+e),Gl)
                    == recursiveDividedCohomology({1,p,d,e,n}));
            )));
        )))
///

TEST /// -- Test 56: The incidence correspondence for n=2 
    R = ZZ[u,v,Inverses=>true,MonomialOrder=>Lex];
    scan({2,3}, p -> (
        assert(incidenceCohomology({0,p,3,-2},R) == (u*v)^2*(u+v));
        assert(incidenceCohomology({1,p,2,-4},R) == (u*v)^3);
        assert(incidenceCohomology({0,p,2,-4},R) == 0);
        ))
///

TEST /// -- Test 57
    R = QQ[x,y];
    assert hasWLP(R,ideal(x,y));
    assert hasWLP(R,(ideal(x,y))^2);
    assert hasWLP(R,(ideal(x,y))^4);
    assert hasWLP(R,ideal(x^2,y),GorensteinAlg=>true);
    assert hasWLP(R,ideal(x,y),GorensteinAlg=>true);
///

TEST /// -- Test 58: WLP when x+y is not a WLP-element
    R = ZZ/2[x,y];
    I = ideal(x^2+y^2,y^3);
    assert hasWLP(R,I);
    assert hasWLP(R,I,GorensteinAlg=>true);
///

TEST /// -- Test 59
    R = ZZ/2[x,y,z];
    I = ideal(x^2,y^2,z^2);
    assert not hasWLP(R,I);
    assert not hasWLP(R,I,MonomialAlg=>true);
    assert not hasWLP(R,I,GorensteinAlg=>true);
    R = QQ[x,y,z];
    I = ideal(x^3,y^3,z^3,x*y*z);
    assert not hasWLP(R,I);
    assert not hasWLP(R,I,MonomialAlg=>true);
///

TEST /// --Test 60: 
scan({2,3,5}, p -> scan(1..6, k -> (
    q := p; while q <= k do q = p*q;
    qprime := q//p;
    k0 := k//qprime; k1 := k%qprime;
    scan(-6..12, d -> (
        dbar := d%q;
        predicted := dbar//qprime >= k0 and member(dbar%qprime,{k1,qprime-1});
        L := splittingPrincipalParts(p,d,k);
        assert((min L == max L) == predicted);
        ));
    )));
///

TEST /// -- Test 61
    fails = f -> try (f();false) else true;
    scan({1,4,-2}, p -> (
        assert fails(() -> splittingPrincipalParts(p,3,2));
        assert fails(() -> splittingFdr(p,3,2));
        assert fails(() -> hanMonsky(p,{2,3}));
        assert fails(() -> hasWLP(p,{2,3}));
        assert fails(() -> hasWLP(p,{2,3},HmMethods=>true));
        assert fails(() -> hasSLP(p,{2,3}));
        assert fails(() -> monomialCIsWithoutWLP(p,3,6));
        assert fails(() -> recursiveDividedCohomology({1,p,2,2,3}));
        assert fails(() -> incidenceCohomology({1,p,2,-3,3}));
        assert fails(() -> verlindeCohomology(3,p,2));
        ))
///

TEST /// -- Test 62: Invalid cases
    fails = f -> try (f();false) else true;
    assert fails(() -> hasWLP(2,{2,0,3}));
    assert fails(() -> hasWLP(2,{2,0,3},HmMethods=>true));
    assert fails(() -> hasSLP(3,{2,3/2}));
    assert fails(() -> hanMonsky(3,{-1,2}));
    assert fails(() -> splittingPrincipalParts(3,2,-1));
    assert fails(() -> splittingFdr(3,-1,2));
    assert fails(() -> monomialCIsWithoutWLP(3,0,5));
    assert fails(() -> recursiveDividedCohomology({0,3,2,2}));
    assert fails(() -> recursiveDividedCohomology({0,3,-1,2,3}));
    assert fails(() -> recursiveDividedCohomology({0,3,2,2,1}));
    assert fails(() -> nimDividedCohomology(1,-1,2,3));
    assert fails(() -> incidenceCohomology({1,3,2,-3}));
    assert fails(() -> verlindeCohomology(3,0,2));
    assert fails(() -> cohomologyTableDividedPowers(3,2,3,4,2));
    R = ZZ[x,y];
    assert fails(() -> recursiveDividedCohomology({0,3,1,1,3},R));
    assert fails(() -> recursiveDividedCohomology({1,3,0,-2},R));
///

TEST /// -- Test 63: Trivial cases
    scan({0,2,3,5}, p -> (
        assert hasWLP(p,{});
        assert hasSLP(p,{});
        assert hasWLP(p,{1,1,7});
        assert hasSLP(p,{1,1,7});
        assert(hanMonsky(p,{1,1,3}) === hanMonsky(p,{3}));
        assert(splittingFdr(p,4,0) == {});
        assert(splittingFdr(p,2,4) == {0,0,0});
        assert(monomialCIsWithoutWLP(p,4,3) == {});
        ))
///

TEST /// -- Test 64: SLP if and only if the Green-Han-Monsky multiplication is the same as in ch=0
    scan({2,3,5,7}, p -> scan(2..5, a -> scan(a..5, b -> scan(b..5, c -> (
        L := {a,b,c};
        assert(hasWLP(p,L) == hasWLP(p,L,HmMethods=>true));
        assert(hasSLP(p,L) == (hanMonsky(p,L) === hanMonsky(0,L)));
        )))))
///

TEST /// -- Test 65: WLP in a field extension but not in the original field
    R = ZZ/2[x,y];
    I = ideal(x^2*y+x*y^2)+(ideal(x,y))^4;
    assert hasWLP(R,I);
    assert(hilbertFunction(2,R/I) == 3);
    assert(apply({x,y,x+y}, l -> degree(R/ideal(I,l))) == {4,4,4});
///

TEST /// -- Test 66: Large twists in the F_r^d 
    scan({2,3,5}, p -> (
        d := 1000000;
        r := 6;
        F := splittingFdr(p,d,r,Multidegree=>true);
        P := splittingPrincipalParts(p,d,r-1,Multidegree=>true);
        assert(sort apply(F, a -> {-a#0,d-a#1,d-a#2}) == sort P);
        ))
///

TEST /// -- Test 67
    debug IncidenceCorrespondenceCohomology
    scan(2..5, n -> (
        R := ZZ[z_1..z_n];
        ev := map(ZZ,R,toList(n:1));
        scan(2..4, q -> scan(-1..n*(q-1)+2, d -> (
            assert(ev(hqd(q,d,R)) == hqd(q,d,n));
            if d > n*(q-1) then assert(hqd(q,d,R) == 0);
            )));
        ))
///

TEST /// -- Test 68: A higher-dimensional example in the Nim formula
    assert(nimDividedCohomology(1,6,5,11) == 2944173)
    assert(recursiveDividedCohomology({1,2,6,5,11}) == 2944173)
///

end
