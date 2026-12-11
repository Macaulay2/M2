-- -*- coding: utf-8 -*-
--=========================================================================--
--=========================================================================--
--=========================================================================--
-*
Author: Bart Snapp. Revised in May 2016 by David Eisenbud and Branden Stone
This file is in the public domain.
*- 
newPackage(
     "Depth",
     Version => "1.1",
     Date => "December 10, 2026",
     Authors => {
	  {Name => "Bart Snapp", 
	      Email => "snapp.14@osu.edu",
	      HomePage => "https://people.math.osu.edu/snapp.14/"
	      },
	  {Name => "David Eisenbud", 
	      Email => "de@math.berkeley.edu",
	      HomePage => "https://eisenbud.github.io"
	  },
	  {Name => "Branden Stone", 
	      Email => "branden.stone@gtri.gatech.edu",
	      HomePage => "http://stonebranden.com/"
	  }
	  },
     Headline => "aids in computations related to depth",
     PackageExports => {"Complexes"},
     Keywords => {"Commutative Algebra"},
     DebuggingMode => false
     )

--=========================================================================--
     
export{
    "systemOfParameters",
    "regularSequenceCheck",
    "isRegularSequence",
    "inhomogeneousSystemOfParameters",
    "isCM",
    "Sparseness",
    "Bound",
    "Attempts",
    "Seed",
    "Maximal"
    } 
        
--=========================================================================--

-- Take all affine variables, including those in a coefficient tower.
parameterVariableIdeal = R -> (
    if isField R then return ideal map(R^1,R^0,0);
    if not isAffineRing R or isField coefficientRing R then return ideal vars R;
    (S,unused,g) := flattenRing(R,Result=>(Ring,Nothing,RingMap));
    g ideal vars S)

-- Gröbner computations over two successive toField extensions can lose
-- coefficient relations. Use their presentation over the preceding field.
fieldTowerPresentation = (cacheValue symbol fieldTowerPresentation) (R -> (
    if not (isPolynomialRing R or isQuotientRing R) or isField R then return null;
    if not any(R.baseRings,k -> k.?toField) then return null;
    fields := select(R.baseRings,isField);
    if #fields < 3 or not (last fields).?toField or not (fields#(#fields-2)).?toField then return null;
    groundFields := select(fields,k -> not k.?toField);
    if #groundFields == 0 then return null;
    flattenRing(R,CoefficientRing=>last groundFields,Result=>3)))

-- Transport the subquotient itself; a presentation of an image would first
-- compute its syzygies over the original coefficient tower.
transportDepthModule = (f,M) -> subquotient(f ambient M,
    if M.?generators then f M.generators, if M.?relations then f M.relations)

-- A submodule of a free module over a polynomial domain is torsion-free.
polynomialSubmodule = M -> (
    R := ring M;
    isSubmodule M and isPolynomialRing R and isAffineRing R and isField coefficientRing R)

-- Work over a polynomial ring over a field. The map is essential when
-- variables in different levels of a coefficient tower have the same name.
ambientDepthModule = M -> (
    R := ring M;
    (I, f) := flattenRing(R, Result => (Ideal, RingMap));
    S := ring I;
    if not isField coefficientRing S then error "expected an affine algebra over a field";
    if S === R then return (I, f, M);
    -- Nonzero free summands and their graded shifts all have the same depth.
    if isFreeModule M then return (I, f, if I == 0 then module S else comodule I);
    m := f presentation M;
    (I, f, coker(m | (gens I ** target m))))

-- A cyclic quotient of a polynomial ring by c equations of height c is CM.
cyclicCompleteIntersection = (M,c) -> (
    not M.?generators and numgens M == 1 and numcols relations M == c)

-- A positive grading puts the vertex in the support of every nonzero
-- graded module and makes a minimal graded resolution minimal there.
gradedVertexDepth = (M,d) -> (
    n := numgens ring M;
    if d == 0 or cyclicCompleteIntersection(M,n-d) then d else n - length res prune M)

-- At a support prime q, local projective dimension is the last nonzero
-- localized Ext^j(M,S). Scan those supports from the top of the resolution.
-- Stop extending when the observed ranks outgrow a budget based on the direct Ext inputs.
dualDepthBounds = (J,N,F,c,e,upper) -> (
    S := ring N;
    n := numgens S;
    h := n-e;
    stopRank := numgens J * numgens N * upper;
    p := c+2;
    -- Extend the already started resolution until it ends or costs cease
    -- to favor the dual side. A minimal graded resolution has no gaps.
    while numgens F_p != 0 do (
        if numgens F_p > stopRank then return (1,upper);
        p = p+1;
        F = res(N,LengthLimit=>p));
    p = p-1;
    j := p;
    while j > c and max(1,h-j) < upper do (
        if numgens F_(j-1) > stopRank then return (max(1,h-j),upper);
        -- The deficiency module depends on N and j alone, and can be
        -- reused when testing a different ideal on the same module.
        E := N.cache#(symbol dualDepthBounds,j) ??= (
            b := transpose F.dd_j;
            if j == p then coker b else homology(transpose F.dd_(j+1),b));
        if E != 0 then (
            ej := dim(E/J);
            if ej >= 0 then upper = min(upper,n-ej-j));
        j = j-1);
    (upper,upper))

-- For positively graded data these modules have the same Hilbert denominator.
regularHilbertQuotient = (X,M,N) -> (
    D := degreesRing ring M;
    h := poincare N;
    h != 0 and h == product(X,x -> 1-D_(degree x)) * poincare M)

relativeDepth = (J,M) -> (
    S := ring M;
    if J == S then return infinity;
    if isFreeModule M then return codim J;
    -- Forget a nonpositive grading before calling Hom or Ext: a degree-zero
    -- polynomial can otherwise be mistaken for a scalar in graded computations.
    if heft S === null then (
        T := newRing(S, Degrees => toList(numgens S:1), Heft => {1});
        g := map(T,S,vars T);
        return relativeDepth(ideal(g gens J),g ** M));
    atVertex := isHomogeneous M and isHomogeneous J;
    -- grade is infinite precisely when V(J) misses the support of M.
    fiber := if not atVertex then M/J;
    if fiber =!= null and fiber == 0 then return infinity;
    d := dim M;
    if d == 0 then return 0;
    if atVertex and dim J == 0 then return gradedVertexDepth(M,d);
    c := numgens S - d;
    ci := cyclicCompleteIntersection(M,c);
    if not ci and numgens J > 1 then (
        used := join(if M.?generators then indices M.generators else {},
            if M.?relations then indices M.relations else {});
        -- Over the polynomial subring on disjoint variables, M is free:
        -- it is the tensor product of that subring with a nonzero vector space.
        if not any(indices gens J,i -> member(i,used)) then return codim J;
        if leadTerm gens J == gens J then (
            mon := monomialIdeal gens J;
            if numgens mon == 0 then return 0;
            -- Grade depends only on the radical. Squarefree monomials generate it.
            root := monomialIdeal apply(mon_*,f -> product support f);
            if root =!= mon or numgens root < numgens J then J = ideal root;
            -- An independent coordinate is regular on M. Modulo this coordinate,
            -- the other minimal monomial generators and the module matrices are
            -- defined over the remaining variables, with the same relative grade.
            independent := select(root_*,f -> (
                v := indices f;
                #v == 1 and not member(first v,used)));
            if #independent > 0 then (
                rest := select(root_*,f -> not member(f,independent));
                if #rest == 0 then return #independent;
                return #independent + relativeDepth(ideal rest,M))));
    if not ci then (
        -- On a noncyclic graded module the simultaneous multiplication map
        -- has many rows. A regular sequence of the full possible length
        -- can be certified from the Hilbert numerators before taking its kernel.
        r := numgens J;
        if atVertex and numgens M > 1 and r >= 3 and r <= d then (
            fiber = M/J;
            fiberCodimension := d - dim fiber;
            if fiberCodimension == 0 then return 0;
            if fiberCodimension == r and regularHilbertQuotient(J_*,M,fiber) then return r);
        if not isInjective(transpose gens J ** id_M) then return 0;
        if numgens J == 1 then return 1);
    e := dim(if fiber === null then M/J else fiber);
    if ci then return d-e;
    -- At a minimum-height prime of Supp(M/J), local dimension is at most d-e.
    upper := min(d-e,numgens J);
    if upper <= 1 then return upper;
    -- For a many-generator ideal it can cost less to resolve M than S/J.
    -- In a minimal graded resolution, a zero free module ends the complex.
    lower := 1;
    if isHomogeneous M and numgens J > c+1 then (
        N := prune M;
        F := res(N,LengthLimit=>c+2);
        if numgens F_(c+2) == 0 then (
            if numgens F_(c+1) == 0 then return d-e;
            -- Local projective dimension is c or c+1. The top Ext module E
            -- detects the latter. Grade drops by one precisely when E meets
            -- a component of Supp(M/J) of dimension e at its generic point.
            E := coker transpose F.dd_(c+1);
            return if dim(E/J) == e then d-e-1 else d-e);
        if upper > 2 then (lower,upper) = dualDepthBounds(J,N,F,c,e,upper));
    -- Hom(F_i,M) is the dual of the free module F_i tensored with M.
    -- Only exactness here matters, so avoid constructing Yoneda maps for Ext.
    if lower == upper then return upper;
    Q := comodule J;
    for i from lower to upper-1 do (
        F := freeResolution(Q,LengthLimit=>i+1);
        b := dd^F;
        incoming := transpose b_i ** id_M;
        outgoing := transpose b_(i+1) ** id_M;
        if homology(outgoing,incoming) != 0 then return i);
    upper)

-- Ext commutes with finite direct sums. Use the summands retained by Core.
summandDepth = (M,depthOf) -> (
    d := infinity;
    for N in components M do (
        d = min(d,depthOf N);
        if d == 0 then break);
    d)

relativeModuleDepth = (J,M) -> (
    R := ring M;
    if ring J =!= R then error "expected an ideal and module over the same ring";
    if not isCommutative R then error "'Depth' not implemented yet for noncommutative rings.";
    if M.cache.?components and not isFreeModule M then
        return summandDepth(M,N -> depth(J,N));
    tower := fieldTowerPresentation R;
    if tower =!= null then (
        forward := tower#1;
        return depth(ideal(forward gens J),transportDepthModule(forward,M)));
    if M == 0 or J == R then return infinity;
    if isField R then return 0;
    if isFreeModule M and isPolynomialRing R and isField coefficientRing R then return codim J;
    -- Every entry of a one-row presentation annihilates its cyclic quotient.
    -- Compare scalar entries so that shifts of its free generator do not matter.
    if not M.?generators and M.?relations and numrows M.relations == 1 and numcols M.relations <= 8 then (
        rels := M.relations;
        F := gens J;
        if numcols F == 1 then (
            if any(numcols rels,i -> F_(0,0) == rels_(0,i)) then return 0)
        else if numcols F == numcols rels and all(numcols F,i -> F_(0,i) == rels_(0,i)) then return 0);
    -- For a principal ideal, its Koszul homology is the kernel and cokernel
    -- of scalar multiplication. A nonzero homogeneous quotient supported at
    -- the graded vertex cannot have grade infinity.
    if numgens J == 1 and isAffineRing R and isField coefficientRing R and heft R =!= null then (
        x := J_0;
        if x == 0 then return 0;
        if polynomialSubmodule M then return 1;
        if isFreeModule M and numgens M > 1 then M = R^1;
        if isHomogeneous x and isHomogeneous M then (
            if isPolynomialRing R and dim M == 0 then return 0)
        else if M/J == 0 then return infinity;
        return if isInjective(x * id_M) then 1 else 0);
    (I,f,N) := ambientDepthModule M;
    relativeDepth(if ring I === R then J else I + ideal(f gens J), N))

depth(Ideal,Module) := ZZ => (J,M) -> (
    cache := youngest(J.cache,M.cache.cache);
    cache#(depth,J,M) ??= relativeModuleDepth(J,M))

TEST/// --- test 0
A = QQ[x_1..x_3]/ideal(x_1^2, x_1*x_2)
assert( depth A === 1 )
assert( depth(ideal(1_A),A) === infinity )
///

TEST/// --- test 1
S = ZZ/101[x_1..x_4];
J = ideal vars S;
T = S/J^5;
I = ideal vars T;
assert( depth(I,T) === 0 )
assert( depth(I,T^1) === 0 )
assert( depth T === 0 )
///     

TEST/// --- test 2
S = ZZ/101[x_1..x_(9)]
I = minors(2, genericMatrix(S,x_1,3,3))
M = S^1/I;
J = (ideal vars S)^1;
assert( depth(J,M) === 5 )
assert( depth M === 5 )
///

TEST/// --- test 3
S = ZZ/101[x_1..x_(9)]
I = minors(2, genericMatrix(S,x_1,3,3))
M = S^1/I;
J = (ideal vars S)^2;
assert( depth(J,M) === 5)
///

TEST/// --- test 4
S = ZZ/101[x_1..x_(15)]
I = minors(3, genericMatrix(S,x_1,3,5))
M = (S/I)^1;
J = (ideal vars (S/I))^2;
assert( depth M === 12 )
assert( depth(J,M) === 12 )
///

TEST/// --- test 5
S = ZZ/101[x,y,z,w]
I = minors(2, matrix{{x,y,z},{y,z,w}} )
SS = S/I
assert( apply( 4, i -> (depth( ideal(vars SS)_(toList(0..i)), SS))) === {1,1,1,2} )
assert( apply( 4, i -> (depth( ideal(vars SS)_(toList(0..i)), SS^1))) === {1,1,1,2} )
///


TEST/// --- test 5.5
S = ZZ/101[x_1..x_16]
X = genericMatrix(S,x_1,4,4)
R = S/ideal det X
Y = sub(X,R)
M = R^1/minors(3,Y)
assert(depth(minors(2,Y),M) == 5)
///

-----------------------------------------------------------------------------

depth(Module) := ZZ => (cacheValue symbol depth) (M -> (
    R := ring M;
    if not isCommutative R then error "depth undefined for noncommutative rings";
    if M.cache.?components and not isFreeModule M then return summandDepth(M,depth);
    tower := fieldTowerPresentation R;
    if tower =!= null then (
        forward := tower#1;
        return depth(ideal(forward gens parameterVariableIdeal R),transportDepthModule(forward,M)));
    if M == 0 then return infinity;
    if isField R then return 0;
    (I,f,N) := ambientDepthModule M;
    S := ring N;
    if isFreeModule N then return numgens S;
    if heft S =!= null and isHomogeneous N then return gradedVertexDepth(N,dim N);
    relativeDepth(ideal vars S,N)))

-----------------------------------------------------------------------------

depth(Ideal,Ring) := ZZ => (I,A) -> (
     depth(I,module A)
     )

-----------------------------------------------------------------------------

--depth(Ideal,QuotientRing) := ZZ => (I,A) -> (
--     R := ambient A;
--     if isField coefficientRing A and isPolynomialRing R and I == ideal gens A and isHomogeneous ideal A then (
--	  d := dim R;
--	  d - length res(ideal A, LengthLimit => d)) else 
--     depth(I,module A)
--     )

-----------------------------------------------------------------------------

depth(Ring) := ZZ => A -> depth module A


-----------------------------------------------------------------------------

depth(Ideal,Ideal) := ZZ => (I,A) -> (
     depth(I,module A)
     )

-----------------------------------------------------------------------------

-- Deprecated Code (Branden Stone)
--depth(Ideal,PolynomialRing) := ZZ => (I,A) -> (
--     if isField coefficientRing A then codim I else depth(I,module A)
--     ) -- if we can compute dimensions over ZZ, then we can remove this if-then statement

-----------------------------------------------------------------------------



--=========================================================================--

-- A final surjective multiplication makes the full sequence improper.
-- Counting injective steps alone does not require building the last cokernel.
regularPrefixLength = (X,M,requireProper) -> (
    R := ring M;
    if isFreeModule M and numgens M > 1 then M = R^1;
    start := 0;
    if #X > 0 and polynomialSubmodule M then (
        x := promote(X_0,R);
        if x != 0 then (
            if #X == 1 then return if requireProper and (M == 0 or isUnit x) then 0 else 1;
            M = coker(x * id_M);
            start = 1));
    for i from start to #X-1 do (
        f := X_i * id_M;
        if not isInjective f then return i;
        if i+1 < #X then M = coker f
        else if requireProper and isSurjective f then return i);
    #X)

regularSequenceCheck = method()
regularSequenceCheck(List, Module) := ZZ => (X,M) -> (
    X = splice X;
    R := ring M;
    tower := fieldTowerPresentation R;
    if tower === null then regularPrefixLength(X,M,false) else (
        f := tower#1;
        regularPrefixLength(apply(X,x -> f promote(x,R)),transportDepthModule(f,M),false)))
regularSequenceCheck(List, Ring) := ZZ => (X,A) -> regularSequenceCheck(X,A^1)
regularSequenceCheck(Matrix, Module) := ZZ => (X,M) -> regularSequenceCheck(flatten entries X,M)
regularSequenceCheck(Matrix, Ring) := ZZ => (X,A) -> regularSequenceCheck(X,A^1)

isRegularSequence = method()
isRegularSequence(List, Module) := Boolean => (X,M) -> (
    R := ring M;
    X = apply(splice X, x -> promote(x,R));
    tower := fieldTowerPresentation R;
    if tower =!= null then (
        f := tower#1;
        return isRegularSequence(apply(X,x -> f x),transportDepthModule(f,M)));
    if #X == 0 then return M != 0;
    if any(X, x -> x == 0) then return false;
    if #X == 1 and polynomialSubmodule M then return M != 0 and not isUnit X_0;
    if isFreeModule M and numgens M > 1 then M = R^1;
    if (instance(R,PolynomialRing) or instance(R,QuotientRing)) and
        isCommutative R and degreeLength R > 0 and isField coefficientRing R and
        heft R =!= null and isHomogeneous M and all(X,isHomogeneous) then
        regularHilbertQuotient(X,M,M/ideal X)
    else regularPrefixLength(X,M,true) == #X)

isRegularSequence(Matrix, Module) := Boolean => (X,M) -> isRegularSequence(flatten entries X,M)
isRegularSequence(List, Ring) := Boolean => (X,A) -> isRegularSequence(X,A^1)
isRegularSequence(Matrix, Ring) := Boolean => (X,A) -> isRegularSequence(X,A^1)

isRegularSequence(List) := Boolean => X -> (
    X = splice X;
    isRegularSequence(X, ring matrix{X}))
isRegularSequence(Matrix) := Boolean => X -> isRegularSequence(X,ring X)

--=========================================================================--

-- The coordinate list is a prime-field basis for finite fields, including
-- algebraic towers declared with toField. The second value is their order.
parameterScalarSpace = k -> (
    if isFinitePrimeField k then return ({1_k},char k);
    if instance(k,GaloisField) then return (apply(k.degree,j -> k_0^j),k.order);
    if instance(k,FractionField) then return (prepend(1_k,gens k),null);
    if isField k and (isPolynomialRing k or isQuotientRing k) then (
        b := flatten entries basis k;
        fields := select(k.baseRings,isField);
        if #fields == 0 then return (b,null);
        (scalars,q) := parameterScalarSpace last fields;
        return (flatten apply(b,x -> apply(scalars,y -> x*promote(y,k))),
            if q =!= null then q^(#b)));
    ({1_k},null))

-- Successive powers leave any fixed finite prime-field span of coefficients.
fractionParameters = k -> if instance(k,FractionField) and char k > 0 then gens k else {}

-- In a positively graded affine algebra over a field, each homogeneous
-- section meets the vertex and drops dimension by at most one.
isPositivelyGradedAffineAlgebra = R -> (not isField R and isAffineRing R and isField coefficientRing R
    and heft R =!= null and isHomogeneous R)

inhomogeneousSystemOfParameters = method(Options => {Sparseness => .5, Bound => 1, Attempts => 100, Maximal => true})
inhomogeneousSystemOfParameters(Ideal,Ring) := Matrix => opts -> (I,A) -> (
    if ring I =!= A then error "expected an ideal of the given ring";
    if not isCommutative A then error "expected a commutative ring";
    if not instance(opts.Attempts,ZZ) or opts.Attempts < 0 then error "expected nonnegative Attempts";
    if not instance(opts.Bound,ZZ) or opts.Bound < 0 then error "expected a nonnegative coefficient Bound";
    sparse := opts.Sparseness;
    if not member(class sparse,{ZZ,QQ,RR}) or sparse < 0 or sparse > 1 then error "expected Sparseness between 0 and 1";
    if not instance(opts.Maximal,Boolean) then error "expected a Boolean Maximal option";
    best := map(A^1,A^0,0);
    tower := fieldTowerPresentation A;
    checkIn := if tower === null then identity else tower#1;
    checkedI := checkIn I;
    c := codim checkedI;
    if c == infinity or c == 0 then return best;
    if opts.Attempts == 0 or sparse == 1 or opts.Bound == 0 then (
        printerr "--warning: no system of parameters found";
        return best);
    f := gens checkedI;
    r := numcols f;
    k := if A === ZZ then ZZ else coefficientRing A;
    if not isField k and isAffineRing A then k = coefficientRing first flattenRing A;
    -- Bound the coordinates in a field basis. Integer samples alone cannot
    -- produce parameters requiring coefficients outside the prime subfield.
    scalars := first parameterScalarSpace k;
    parameters := fractionParameters k;
    bound := opts.Bound;
    graded := isPositivelyGradedAffineAlgebra A;
    -- Independent linear combinations of an equal-degree complete
    -- intersection extend to a homogeneous generating set of height c.
    scalarHeight := tower === null and graded and r == c and isHomogeneous f
        and #unique degrees source f == 1 and (k === QQ or isFinitePrimeField k or instance(k,GaloisField));
    heightOf := if scalarHeight then rank else row -> codim ideal row;
    for trial from 1 to opts.Attempts do (
        if #parameters > 0 and trial > 1 then
            scalars = join(scalars,apply(parameters,u -> u^trial));
        coefficients := if #scalars == 1 then matrix randomMutableMatrix(r,c,1.0*sparse,bound)
            else matrix(k,table(r,c,(i,j) -> if random 1.0 < sparse then 0_k
                    else sum(scalars,b -> (random(2*bound+1)-bound)*b)));
        -- For a scalar-height certificate, defer polynomial multiplication
        -- until a trial improves the result. Independent input generators
        -- ensure that compression removes exactly the same zero columns.
        candidate := compress(if scalarHeight then promote(coefficients,k)
            else f * (if tower === null then coefficients else checkIn promote(coefficients,A)));
        n := numcols candidate;
        if opts.Maximal and n < c or n <= numcols best then continue;
        if scalarHeight or (graded and isHomogeneous candidate) then (
            h := heightOf candidate;
            if h <= numcols best or opts.Maximal and h < c then continue;
            -- In a positive grading, each prefix increases codimension by at
            -- most one. After the first failure, no longer prefix can qualify.
            length := n;
            if h < n then (
                lo := numcols best;
                hi := h+1;
                while hi-lo > 1 do (
                    m := (hi+lo)//2;
                    if heightOf(candidate_{0..m-1}) == m then lo=m else hi=m);
                length = lo);
            if length > numcols best then (
                result := if scalarHeight then compress(f * coefficients) else candidate;
                if length < n then result = result_{0..length-1};
                if tower =!= null then result = tower#2 result;
                if length == c then return result;
                best = result);
            continue);
        prefix := map((ring f)^1,(ring f)^0,0);
        for j from 0 to numcols candidate - 1 do (
            nextPrefix := prefix | candidate_{j};
            if codim ideal nextPrefix != j+1 then break;
            prefix = nextPrefix);
        if tower =!= null then prefix = tower#2 prefix;
        if numcols prefix == c then return prefix;
        if not opts.Maximal and numcols prefix > numcols best then best = prefix);
    if numcols best == 0 then printerr "--warning: no system of parameters found";
    best)

TEST ///  --- test 6
A = ZZ/5051[x, y, z];
I = ideal (x, x*y, y*z);
setRandomSeed()
F = inhomogeneousSystemOfParameters(I,A,Bound=>100,Sparseness=>.9)
assert(numcols F == codim I and codim ideal F == codim I and F % I == 0)
///

-----------------------------------------------------------------------------

inhomogeneousSystemOfParameters(Ring) := Matrix => opts -> A -> inhomogeneousSystemOfParameters(parameterVariableIdeal A,A,opts)
inhomogeneousSystemOfParameters(Ideal) := Matrix => opts -> I -> inhomogeneousSystemOfParameters(I,ring I,opts)

	       
--=========================================================================--

isCM = method()
isCM(Ring) := Boolean => A -> isCM module A

-----------------------------------------------------------------------------

isCM(Module) := Boolean => (M) -> (
    tower := fieldTowerPresentation ring M;
    d := if tower === null then dim M else dim transportDepthModule(tower#1,M);
    d == depth M)

--=========================================================================--
--=========================================================================--

-- Sufficient obstruction for a fixed seed in a small, bigraded monomial input.
-- A projected weight below the split vanishes on V(negative variables, low
-- generators). Weights at or above the split vanish on V(positive variables,
-- high generators). Each locus also contains the seed among its equations.
-- All remaining equations vanish at the origin of every coordinate component.
parameterWeightCertificate = (c,I,J) -> (
    R := ring I;
    seedLength := numgens J;
    -- These work limits only restrict when a certificate is attempted.
    if degreeLength R != 2 or seedLength >= c or numgens R > 16 or numgens I > 32
        or not (isPolynomialRing R or isQuotientRing R) or not isAffineRing R
        or not isField coefficientRing R or degreeLength coefficientRing R != 0 then return null;
    if isQuotientRing R and (
        not isPolynomialRing ambient R or numgens ideal R > 64
        or leadTerm gens ideal R != gens ideal R) then return null;
    if leadTerm gens I != gens I or leadTerm gens J != gens J then return null;
    F := gens I;
    -- Skip zero columns, which have no polynomial degree.
    ids := select(numcols F,i -> F_(0,i) != 0_R);
    if #ids < 2 then return null;
    F = F_ids;
    generatorDegrees := apply(first entries F,degree);
    variableDegrees := degrees R;
    if #unique generatorDegrees < 2 then return null;
    perpendicular := e -> (
        (x,y) := toSequence e;
        d := gcd(x,y);
        if y < 0 or (y == 0 and x > 0) then d = -d;
        {y//d,-x//d});
    directions := take(unique join({{1,0},{0,1}},
        apply(select(unique variableDegrees,e -> e != {0,0}),perpendicular)),8);
    V := vars R;
    budget := 24;
    for L in directions do (
        weight := e -> L#0*e#0+L#1*e#1;
        vw := apply(variableDegrees,weight);
        gw := apply(generatorDegrees,weight);
        levels := sort unique gw;
        -- At the extremes one locus contains all of I, whose height is >= c.
        if #levels > 1 then (
            highBase := gens J | V_(positions(vw,w -> w < 0));
            lowBase := gens J | V_(positions(vw,w -> w > 0));
            for split in drop(levels,1) do (
                if budget == 0 then return null;
                budget = budget-1;
                highHeight := codim ideal(highBase | F_(positions(gw,w -> w < split)));
                if highHeight < c then (
                    lowHeight := codim ideal(lowBase | F_(positions(gw,w -> w >= split)));
                    -- Cutting the two loci to codimension c requires at least
                    -- c-highHeight and c-lowHeight entries of opposite classes.
                    if highHeight+lowHeight < c+seedLength then return {L,split,highHeight,lowHeight}))));
    null)

systemOfParameters = method(Options => {Density => 0, Seed => null, Attempts => 100, Verbose => false})
systemOfParameters(ZZ,Ideal) := opts -> (c,H) -> (
    if c < 0 then error "expected a nonnegative parameter length";
    if not instance(opts.Attempts,ZZ) or opts.Attempts < 0 then error "expected nonnegative Attempts";
    if not member(class opts.Density,{ZZ,QQ,RR}) or opts.Density < 0 or opts.Density > 1 then
        error "expected Density between zero and one";
    R := ring H;
    tower := fieldTowerPresentation R;
    checkIn := if tower === null then identity else tower#1;
    restore := if tower === null then identity else tower#2;
    checkedH := checkIn H;
    height := codim checkedH;
    if height == infinity then error "expected a proper parameter ideal";
    if c > height then error "integer is larger than the codimension of the ideal";
    -- A homogeneous ideal can be presented by inhomogeneous generators.
    I := if isHomogeneous gens checkedH then H else restore trim ideal gens gb checkedH;
    checkedI := checkIn I;
    if not isHomogeneous gens I then error "expected a homogeneous ideal; use inhomogeneousSystemOfParameters";
    cone := isPositivelyGradedAffineAlgebra R;
    -- Outside the cone case, the final codimension does not certify earlier
    -- prefixes because a section may remove an entire component away from the vertex.
    validEarlierPrefixes := F -> all(numcols F - 1, i -> codim ideal F_{0..i} == i+1);
    -- If these generators attain their largest possible height, each subset
    -- does too when all sections pass through their component vertices.
    -- Monomials in a monomial presentation also have a positive ordinary
    -- grading, independently of the supplied degrees.
    subsetHeights := c > 0 and numgens I == height and tower === null and (cone or (
        isAffineRing R and isField coefficientRing R and (
            isPolynomialRing R or isQuotientRing R and isPolynomialRing ambient R
            and leadTerm gens ideal R == gens ideal R) and leadTerm gens I == gens I));
    empty := ideal map(R^1,R^0,0);
    seedEntries := set {};
    J := opts.Seed;
    if J === null then J = empty else (
        if not instance(J,Ideal) or ring J =!= R then error "expected a Seed ideal in the input ring";
        if J == 0 then J = empty else (
            if numgens J > c or not isHomogeneous gens J then error "bad Seed ideal";
            if subsetHeights then seedEntries = set first entries gens J;
            if not (subsetHeights and #seedEntries == numgens J
                and isSubset(seedEntries,set first entries gens I)) then (
                seedEntries = set {};
                if codim(checkIn J) != numgens J or (checkIn gens J)%checkedI != 0
                    or not cone and not validEarlierPrefixes(checkIn gens J) then error "bad Seed ideal")));
    fixedSeed := J;
    attained := numgens J;
    if attained == c then return J;
    -- All coefficient-level variables take part in the graded degree slices.
    if isAffineRing R and not isField R and not isField coefficientRing R then (
        (S,f,g) := flattenRing(R,Result=>3);
        result := g systemOfParameters(c,f I,opts,Seed=>f J);
        if degreeLength R > 1 and not all(flatten entries gens result,isHomogeneous) then
            error "the flattened presentation did not preserve the input multigrading";
        return result);
    positiveGrading := degreeLength R == 1 and heft R =!= null and all(degrees R,e -> first e > 0);
    if attained == 0 and numgens I == c then (
        ds := degrees source gens I;
        candidate := if positiveGrading and ds != sort ds then
            ideal sort(gens I,DegreeOrder=>Ascending,MonomialOrder=>Descending) else I;
        if height == c and (cone or subsetHeights or validEarlierPrefixes(checkIn gens candidate)) then return candidate);

    -- A full-height list of monic monomials in a polynomial ring is
    -- already its minimal monomial generating set.
    monicMonomials := subsetHeights and attained > 0 and #seedEntries == attained
        and isPolynomialRing R and leadTerm gens I == gens I
        and all(first entries gens I,h -> leadCoefficient h == 1);
    F := sort(if monicMonomials then gens I else restore gens trim checkedI,
        DegreeOrder=>Ascending,MonomialOrder=>Descending);
    multigraded := degreeLength R > 1;
    if multigraded and not isHomogeneous F then
        F = sort(gens I,DegreeOrder=>Ascending,MonomialOrder=>Descending);
    degs := degrees source F;
    certify := positiveGrading and cone;
    groups := if positiveGrading then sort unique degs else unique degs;
    byDegree := partition(i -> degs#i,toList(0..#degs-1));
    if subsetHeights and #seedEntries == attained and numcols F == height
        and (cone or leadTerm F == F) then (
        -- Preserve the order of the ordinary degree-group scan. Trimming can
        -- change generators, so confirm that all seed entries still occur.
        ids := select(flatten apply(groups,d -> byDegree#d),i -> not member(F_(0,i),seedEntries));
        if #ids == height-attained then (
            tail := F_(take(ids,c-attained));
            return ideal(if attained == 0 then tail else gens J | tail)));
    den := if opts.Density == 0 then min(1.,(1.+c)/numcols F) else 1.*opts.Density;
    accept := candidate -> (
        if candidate != 0 and (not multigraded or isHomogeneous candidate_(0,0)) then (
            if multigraded and not isHomogeneous candidate then candidate = matrix {{candidate_(0,0)}};
            K := if attained == 0 then ideal candidate else ideal (gens J | candidate);
            -- A nonzero element of a proper ideal in a polynomial domain has height one.
            if (attained == 0 and certify and tower === null and isPolynomialRing R)
                or codim(checkIn K) == attained+1 then (J = K; attained = attained+1)));
    -- After sampling fails, test the degree-d component modulo the fixed
    -- prefix. Over a finite field, scalar multiples describe the same trial.
    certifyDegree := (columns,d,limit,providedSpan) -> (
        k := coefficientRing R;
        (scalars,q) := parameterScalarSpace k;
        maxClasses := max(256,opts.Attempts);
        if providedSpan and q === null then return;
        if not providedSpan and q === null and all(degrees R,e -> e == {1}) then
            error("parameter search exhausted in degree " | toString d | "; increase Attempts");
        while attained < limit do (
            -- The columns lift a field basis of (I+J)/J in this degree.
            checkedColumns := if providedSpan then columns else checkIn columns;
            checkedJ := checkIn J;
            b := if not providedSpan then basis(d,subquotient(checkedColumns,gens checkedJ),Limit=>maxClasses+1);
            n := if providedSpan then numcols checkedColumns else numcols b;
            if n == 0 then break;
            if n > maxClasses then (
                if providedSpan then return;
                error("degree certification limit reached at " | toString d | "; increase Attempts"));
            slice := if providedSpan then checkedColumns else checkedColumns * map(source checkedColumns,source b,b);
            if codim(checkedJ + ideal slice) == attained then break;
            if q === null then error("parameter search exhausted in degree " | toString d | "; increase Attempts");
            classes := 0;
            for j to n-1 do (
                classes = q*classes+1;
                if classes > maxClasses then (
                    if providedSpan then return;
                    error("degree certification limit reached at " | toString d | "; increase Attempts")));
            if n == 1 then (
                oldLength := attained;
                accept(restore(slice_{0}));
                if attained == oldLength then break) else (
                -- Enumerate the projective points by the first nonzero entry,
                -- normalized to one, followed by arbitrary field elements.
                p := char k;
                coeffs := if q == p then apply(q,i -> promote(i,R)) else
                    apply(q,i -> promote(sum(#scalars,j -> ((i//p^j)%p)*scalars#j),R));
                if tower =!= null then coeffs = apply(coeffs,a -> checkIn a);
                previous := attained;
                scan(n,pivot -> (
                    tail := n-1-pivot;
                    for a to q^tail-1 do (
                        f := slice_(0,pivot) + sum(tail,j -> coeffs#((a//q^j)%q)*slice_(0,pivot+j+1));
                        accept(restore matrix {{f}});
                        if attained != previous then break);
                    if attained != previous then break));
                if attained == previous then break)));

    parameters := if isAffineRing R then fractionParameters coefficientRing R else {};
    searchDegree := (columns,d,limit,scalarOnly) -> (
        density := den;
        attempts := opts.Attempts;
        targetDegree := if not scalarOnly then R^{-d};
        checkedColumns := if scalarOnly then columns else checkIn columns;
        k := if scalarOnly then coefficientRing R;
        scalars := if scalarOnly then first parameterScalarSpace k else {1_R};
        trial := 0;
        while attained < limit do (
            if opts.Verbose then << "degree " << d << ", density " << density << ", attempts " << attempts << endl;
            for j to attempts-1 do (
                if attained == limit then break;
                if scalarOnly then (
                    if #parameters > 0 then (
                        trial = trial+1;
                        scalars = join(scalars,apply(parameters,u -> u^trial)));
                    -- Sampling in k rather than its degree-zero extension
                    -- inside R keeps the combinations in this finite span.
                    value := sum(numcols checkedColumns,i -> (
                        a := if random 1.0 >= density then 0_k
                            else if char k > 0 then sum(scalars,b -> random(char k)*b)
                            else if #scalars > 1 then sum(scalars,b -> random(QQ)*b)
                            else if isField k then random k else promote(random ZZ,k);
                        checkedColumns_(0,i) * checkIn(promote(a,R))));
                    accept(restore matrix {{value}}))
                else (
                    m := random(source columns,targetDegree,Density=>density);
                    if #parameters > 0 then (
                        trial = trial+1;
                        scalars = join(scalars,apply(parameters,u -> promote(u^trial,R)));
                        -- Preserve shifts while resampling each monomial.
                        m = map(target m,source m,applyTable(entries m,h ->
                            sum(terms h, term -> term * sum(scalars,b -> random(char R)*b)))));
                    accept(restore(checkedColumns * checkIn m))));
            if density == 1 then break;
            density = min(1.,density+.1);
            attempts = 20);
        if attained < limit and certify then certifyDegree(columns,d,limit,false));

    -- Sample a finite span in one actual multidegree. This needs no heft
    -- vector, even when the full homogeneous component is infinite.
    trySpan := (checkedColumns,d) -> (
        if tower =!= null then (
            ids := select(numcols checkedColumns,i -> (
                h := restore checkedColumns_(0,i);
                h != 0 and isHomogeneous h and degree h == d));
            checkedColumns = checkedColumns_ids);
        if numcols checkedColumns == 0 then return;
        limit := min(c,codim(checkIn J + ideal checkedColumns));
        if attained >= limit then return;
        searchDegree(checkedColumns,d,limit,true);
        if attained < limit then accept(restore matrix {{sum first entries checkedColumns}});
        if attained < limit and isField coefficientRing R then
            certifyDegree(checkedColumns,d,limit,true));
    -- Each added homogeneous generator raises codimension by at most one.
    -- If a block achieves the largest possible increase, every prefix does
    -- too. If it achieves no increase, none of its columns can be accepted.
    gradedBlocks := #degs > 4 and cone;
    scanBlock := null;
    scanBlock = (ids,h) -> (
        if h == attained or attained == c then return;
        if h == attained+#ids then (
            n := min(c-attained,#ids);
            J = ideal (gens J | F_(take(ids,n)));
            attained = attained+n;
            return);
        if #ids <= 4 then (
            scan(ids,i -> (if attained == c or attained == h then break; accept F_{i}));
            return);
        m := #ids//2;
        left := take(ids,m);
        scanBlock(left,codim checkIn ideal (gens J | F_left));
        if attained < c and attained < h then (
            right := drop(ids,m);
            scanBlock(right,codim checkIn ideal (gens J | F_right))));
    seen := {};
    for k to #groups-1 do (
        d := groups#k;
        ids := byDegree#d;
        seen = join(seen,ids);
        if gradedBlocks and #ids > 4 then (
            remaining := c-attained;
            if remaining < #ids//2 and remaining <= 4 then (
                scan(take(ids,remaining),i -> accept F_{i});
                if attained == c then return J;
                ids = drop(ids,remaining));
            h := if #groups == 1 and #ids == #seen then height else codim checkIn ideal (gens J | F_ids);
            scanBlock(ids,h))
        else scan(ids,i -> (if attained == c then break; accept F_{i}));
        if attained == c then return J;
        -- Single generators have already been tried. With fewer than one
        -- selected column on average, try a pair before making sparse draws.
        if k == 0 and certify and attained+1 == c and opts.Attempts > 0 and #ids >= 2 and den*#ids < 1 then (
            used := set first entries gens J;
            pair := select(2,ids,i -> not member(F_(0,i),used));
            if #pair == 2 then (
                accept(F_{pair#0} + F_{pair#1});
                if attained == c then return J));
        -- In a nonpositive multigrading trySpan already checks the height
        -- of the current degree group, which bounds its possible progress.
        if multigraded and not cone then (
            trySpan(checkIn F_ids,d);
            if attained == c then return J;
            continue);
        columns := F_seen;
        -- Later products of these generators stay in the same ideal.
        -- Its codimension bounds all progress possible at the current degree.
        limit := if k == #groups-1 then c else min(c,codim(checkIn(J + ideal columns)));
        if attained < limit then (
            if multigraded then (
                -- Include multiples of lower-degree generators that
                -- already reach this degree, even across a large gap.
                checkedColumns := checkIn columns;
                bound := max(256,opts.Attempts);
                checkedDegree := degree(checkIn F_(0,first(byDegree#d)));
                b := basis(checkedDegree,subquotient(checkedColumns,checkIn gens J),Limit=>bound+1);
                if numcols b > bound then searchDegree(columns,d,limit,false)
                else if numcols b > 0 then
                    trySpan(checkedColumns * map(source checkedColumns,source b,b),d))
            else searchDegree(columns,d,limit,false);
            if attained == c then return J;
            if k < #groups-1 and positiveGrading then (
                for e from first d+1 to first(groups#(k+1))-1 do (
                    if attained == limit then break;
                    searchDegree(columns,{e},limit,false));
                if attained == c then return J)));
    if multigraded then (
        obstruction := if tower === null then parameterWeightCertificate(c,I,fixedSeed);
        if obstruction =!= null then (
            (direction,split,highHeight,lowHeight) := toSequence obstruction;
            error("no multihomogeneous parameter system of the requested length extends the supplied seed"
                | " (projected weight " | toString direction | ", split " | toString split
                | ", locus codimensions " | toString {highHeight,lowHeight} | ")"));
        -- A multihomogeneous parameter may first occur at a degree shared
        -- by multiples of generators with different, incomparable degrees.
        checkedF := checkIn F;
        variables := checkIn vars R;
        spans := new MutableHashTable;
        degreeOrder := new MutableList;
        remainingProducts := max(256,opts.Attempts);
        frontier := apply(numcols F,i -> (checkedF_(0,i),i,0));
        addTerm := (d,h,origin) -> (
            bucket := spans#d ??= (degreeOrder##degreeOrder = d; new MutableList);
            bucket##bucket = (h,origin));
        scan(frontier,node -> addTerm(degs#(node#1),node#0,node#1));
        -- An internally chosen prefix need not extend. Keep the supplied seed
        -- and use a different input generator to start another greedy search.
        -- The homogeneous combinations reuse the degree slices already found.
        start := numgens fixedSeed;
        remainingRetries := remainingProducts;
        retryFromSeed := reserve -> (
            if attained == start or remainingRetries <= reserve then return false;
            stalled := J;
            stalledLength := attained;
            firstChoice := J_start;
            choices := apply(select(numcols F,i -> F_(0,i) != firstChoice),i -> F_{i});
            if attained > start+1 then choices = append(choices,matrix {{firstChoice}});
            -- In each degree, take the earliest distinct multiple from each
            -- originating generator. The breadth-first order favors fewer
            -- factors even when variables of degree zero give an infinite slice.
            pairChoices := new MutableList;
            longerChoices := new MutableList;
            for d in toList degreeOrder do (
                if #(spans#d) < 2 then continue;
                usedOrigins := new MutableHashTable;
                usedTerms := new MutableHashTable;
                reps := new MutableList;
                scan(toList spans#d,node -> (
                    h := first node;
                    origin := last node;
                    if not usedOrigins#?origin and not usedTerms#?h then (
                        reps##reps = h;
                        usedOrigins#origin = true;
                        usedTerms#h = true)));
                if #reps > 1 then pairChoices##pairChoices = restore matrix {{reps#0 + reps#1}};
                if #reps > 2 then longerChoices##longerChoices = restore matrix {{sum toList reps}});
            combinations := select(join(toList pairChoices,toList longerChoices),h -> h != 0);
            budget := remainingRetries-reserve;
            if #combinations == 0 and cone and numcols F <= budget then (
                -- Every subset of a full-height list cuts by its length.
                -- If too few generators can even begin at the fixed seed,
                -- reordering those generators cannot complete the list.
                eligible := select(numcols F,i -> codim(checkIn fixedSeed + ideal checkIn F_{i}) == start+1);
                budget = budget - numcols F;
                if #eligible < c-start then choices = {}
                else (
                    eligibleEntries := apply(eligible,i -> F_(0,i));
                    choices = select(choices,h -> member(h_(0,0),eligibleEntries))));
            for choice in choices do (
                if budget == 0 then break;
                J = fixedSeed; attained = start;
                budget = budget-1; accept choice;
                if attained == start then continue;
                for h in combinations do (
                    if budget == 0 or attained == c then break;
                    budget = budget-1; accept h);
                for i to numcols F-1 do (
                    if budget == 0 or attained == c then break;
                    budget = budget-1; accept F_{i});
                if attained == c then return true);
            remainingRetries = reserve+budget;
            J = stalled; attained = stalledLength;
            false);
        -- An obstruction for a generated prefix only invalidates that branch.
        -- Try another start as soon as the first products are available.
        deadPrefix := tower === null and attained > start and
            parameterWeightCertificate(c,I,J) =!= null;
        firstLayer := true;
        rootHeight := new MutableHashTable;
        while #frontier > 0 and remainingProducts > 0 do (
            next := new MutableList;
            touched := new MutableList;
            scan(toList frontier,node -> (
                if remainingProducts == 0 then break;
                -- Nondecreasing variable indices generate each monomial once.
                for i from node#2 to numgens R-1 do (
                    if remainingProducts == 0 then break;
                    remainingProducts = remainingProducts-1;
                    h := node#0 * variables_(0,i);
                    original := restore h;
                    if h != 0 and isHomogeneous original then (
                        d := degree original;
                        next##next = (h,node#1,i);
                        addTerm(d,h,node#1);
                        if not deadPrefix then touched##touched = d))));
            if deadPrefix then (
                if firstLayer and retryFromSeed(remainingRetries//2) then return J;
                firstLayer = false)
            else scan(unique toList touched,d -> (
                bucket := toList spans#d;
                roots := unique apply(bucket,last);
                -- Multiples of a single generator cannot gain more height
                -- than that generator itself in the presence of this prefix.
                if #roots > 1 or (rootHeight#(attained,first roots) ??=
                    codim(checkIn J + ideal checkedF_{first roots})) > attained then (
                    trySpan(matrix {unique apply(bucket,first)},d);
                    if attained == c then break)));
            if attained == c then return J;
            frontier = next);
        if retryFromSeed(0) then return J;
        error "no multihomogeneous system of the requested length found within the search budget; increase Attempts");
    error "no homogeneous system of the requested length found in the searched degrees")

systemOfParameters Ideal := opts -> I -> (
    tower := fieldTowerPresentation ring I;
    c := codim(if tower === null then I else tower#1 I);
    if c == infinity then error "expected a proper parameter ideal";
    systemOfParameters(c,I,opts))

systemOfParameters Ring := opts -> R -> (
    tower := fieldTowerPresentation R;
    d := dim(if tower === null then R else tower#0);
    H := if d == 0 then ideal map(R^1,R^0,0) else parameterVariableIdeal R;
    systemOfParameters(d,H,opts))


TEST///  --- test 7
n = 5
m=2
S = ZZ/101[x_0..x_(n-1)]
I = ideal apply (subsets(n,m), s -> product apply(s, i-> x_i))
R = S/I
setRandomSeed 0
J = systemOfParameters(ideal vars R, Density =>.1)
assert(numgens J == 1 and codim J == 1 and (gens J)%(ideal vars R) == 0)
setRandomSeed 0
assert(systemOfParameters(R, Density =>.1) == J)
///

TEST///  --- test 8
S = ZZ/101[a]
J = ideal"a-a2,a+a2"
assert( systemOfParameters(1,J) === ideal "a" )
assert( isRegularSequence gens systemOfParameters J === true)
///

TEST///  --- test 9
S = ZZ/101[a,b,c]

I = ideal"cb,b2,ab,a2"
assert( systemOfParameters I == ideal"a2,b2" )
assert( systemOfParameters(codim I, I) == ideal"a2,b2" )
assert( systemOfParameters(codim I, I, Density => 1, Attempts =>2) == ideal"a2,b2" )
assert( isRegularSequence gens systemOfParameters I === true)

     
I = ideal"cb,b2,a2"
assert( systemOfParameters(1,I) == ideal"a2" )
assert( isRegularSequence gens systemOfParameters I === true)

I = ideal"ab,ac,bc"
sopI = systemOfParameters(codim I, I)
assert( numgens sopI  ==  codim I )
assert( (gens sopI)%I == 0 and codim sopI == codim I )
assert( isRegularSequence gens systemOfParameters I === true)

--systemOfParameters(I, Attempts => 1, Density => .01)
--systemOfParameters(I, Attempts => 10000, Density => .01)     
///

TEST///  --- test 10
n=5;m=2;     
S = ZZ/101[vars(0..n-1)]

I = ideal apply(numgens S, 
    j-> product flatten( (for k to j-1 list S_k)| (for k from j+1 to numgens S-1 list S_k)))
sopI = systemOfParameters(I, Density => .2,  Attempts => 1000)
assert( numgens sopI  ==  codim I )
assert( (gens sopI)%I == 0 and codim sopI == codim I )
assert( isRegularSequence gens systemOfParameters I === true)
///

TEST///  --- test 11
n=5;m=2;     
S = ZZ/101[vars(0..n-1)]

L = toList(0..n-1)
subs = subsets(L,m)
I = ideal(apply(subs, p -> product(p, i-> S_i)))
sopI = systemOfParameters(I, Density => .2,  Attempts => 1000)
assert( numgens sopI  ==  codim I )
assert( (gens sopI)%I == 0 and codim sopI == codim I )
assert( isRegularSequence gens systemOfParameters I === true)

--     systemOfParameters(I, Density => .2,  Attempts => 1000, Verbose => true)
--     systemOfParameters(I, Verbose =>true)
///

--=========================================================================--
--=========================================================================--

beginDocumentation() -- the start of the documentation

-----------------------------------------------------------------------------

doc ///
   Key
    Depth
   Headline
    Finds the depth of a module or ideal, and systems of parameters in an ideal
   Description
    Text
     There are two major groups of routines: one for finding the depth of an
     ideal or module or ring, or the depth of an ideal on a module; and the other
     for finding relatively sparse systems of homogeneous parameters in an ideal
     (there is an inhomogeneous version too).
     
     The depth of an ideal on a module is a fundamental invariant, a kind
     of arithmetic version of codimension. In many local or graded cases one is interested
     in the depth of the maximal ideal on the module, and then we speak just of the 
     depth of the module (or, when the module is the ring itself, the depth of the ring).
     For a nonzero homogeneous module over a positively graded polynomial ring
     over a field, the Auslander–Buchsbaum formula gives $\operatorname{depth} M = \dim R - \operatorname{pdim}_R M$
     at the graded maximal ideal, where $\operatorname{pdim}$ is the projective dimension. In general,
     $$
     \operatorname{depth}(I,M) = \min\{i \mid \operatorname{Ext}_R^i(R/I,M) \ne 0\}.
     $$
     Both these methods are incorporated.
     
     The parameter routines seek elements of an ideal $I$ whose successive prefixes
     have codimension equal to their length. By default, the target length is $\operatorname{codim} I$.
     In a Cohen–Macaulay local ring a system of parameters is a regular sequence.
     For other rings, use @TO isRegularSequence@ to check regularity separately.

     To find such sequences, one can simply take an appropriate number of
     random linear combinations of the generators of the ideal, and
     this is what's done by @TO inhomogeneousSystemOfParameters@. Since being a
     system of parameters is a matter of certain elements not being in certain prime ideals, this
     succeeds with very high probability over any field of reasonable size. But it 
     produces inhomogeneous elements. When the ideal is
     homogeneous, one generally wants a homogeneous system of parameters;
     this is provided, again probabilistically, by the routine @TO systemOfParameters@.
     
     Here is an example computing depths of modules (that is, the depths of the
     maximal ideal on the module):
    Example
     S = ZZ/101[a,b,c,d]
     K = koszulComplex vars S
     apply(numgens S, i-> depth coker K.dd_(i+1))
    Text
     and here is one computing systems of parameters. The "@TT "Density"@" (a number between
     $0$ and $1$) is a measure of the sparseness sought, and "@TT "Attempts"@" bounds
     the number of probabilistic attempts.
    Example
     I = ideal"ab,bc,cd2,da"
     codim I
     setRandomSeed 0
     systemOfParameters(I, Density => .1, Attempts => 1000, Verbose => true)
     inhomogeneousSystemOfParameters I     
   SeeAlso
    depth
    inhomogeneousSystemOfParameters
    systemOfParameters
///

------------------------------------------------------------
-- DOCUMENTATION systemOfParameters
------------------------------------------------------------
doc ///
   Key
    systemOfParameters
    Seed
    (systemOfParameters, Ideal)
    (systemOfParameters, Ring)    
    (systemOfParameters, ZZ, Ideal)
    [systemOfParameters,Attempts]
    [systemOfParameters,Density]
    [systemOfParameters,Verbose]        
    [systemOfParameters,Seed]            
   Headline
    finds a relatively sparse homogeneous system of parameters in an ideal
   Usage
    J = systemOfParameters I
    J = systemOfParameters (i,I)
   Inputs
    I:Ideal
     a proper homogeneous ideal
    i:ZZ
     nonnegative and at most the codimension of $I$
    Verbose => Boolean
    Attempts => ZZ
    Density => RR
     or QQ or ZZ; will be converted to RR
    Seed => null
    Seed => Ideal
   Outputs
    J:Ideal
     generated by a homogeneous system of parameters of length $i$ contained in $I$
   Description
    Text
     The method looks first for parameters among the generators of $I$, then
     tries sparse random combinations of the given @TT "Density"@. The option
     @TT "Attempts"@ sets the initial number of random trials per degree.

     If the option @TT "Seed"@ is given, its generators must form part of a
     homogeneous system of parameters in $I$. They are used as the beginning
     of the system of parameters constructed.
    Example
     S = ZZ/101[a,b,c,d]
     I = ideal"ab,bc,cd,da"
     codim I
     setRandomSeed 0
     inhomogeneousSystemOfParameters I
     systemOfParameters I
     systemOfParameters(I, Density => .1, Attempts => 1000, Verbose => true)
   Caveat
    Over a very small field there may be no linear form that is a parameter.
    For example, this happens in the one-dimensional ring
    $R = (\mathbb{Z}/2)[x,y]/\bigl((x)\cap(x+y)\cap(y)\bigr)$.
    In a multigrading the search can exhaust its budget even when a system exists.
   SeeAlso
    regularSequenceCheck
    Depth
    inhomogeneousSystemOfParameters
///


-----------------------------------------------------------------------------

doc///
     Key 
     	  (depth, Ideal, Ring)
	  (depth, Ring)
	  (depth, Ideal, Module)
	  (depth, Module)
          (depth, Ideal, Ideal)
     Headline
          computes the depth of a ring
     Usage
          d = depth(I,M)
	  d = depth(M)
	  d = depth(I,I)
     Inputs 
          I:Ideal
	  M:Ring 
	     or Module or Ideal
     Outputs
	  d:ZZ
	    the $I$-depth of a ring, module, or ideal, or $\infty$ if all $\operatorname{Ext}$ groups vanish
     Description
        Text
          The function @TT "depth(I,M)"@ returns the least $i$ for which $\operatorname{Ext}_A^i(A^1/I,M)$
          is nonzero, where $M$ is a module over $A$. It returns $\infty$ if all
          these $\operatorname{Ext}$ groups vanish.
	  For a nonzero free module over a polynomial ring over a field, this equals the
	  codimension of $I$. The one-argument method computes depth at the ideal of all
	  variables in the flattened affine presentation over the coefficient field. A nonzero
	  positively graded module can be treated by the Auslander–Buchsbaum formula there.
          For a multigraded module, depth is still an integer. With a positive heft,
          the resolution retains all degree coordinates. Pass the desired ideal
          explicitly to compute depth at an irrelevant ideal different from the vertex.
          Without a positive heft, relative depth uses the underlying affine presentation.
          For non-Cohen–Macaulay modules over a polynomial ring, the implementation
          can test the supports of the dual $\operatorname{Ext}$ modules against the ideal. It tests
          exactness one degree at a time when that support calculation is too large.
        Example
	  A = QQ[x_1..x_3]/ideal(x_1^2, x_1*x_2)
	  depth A
    	Text
	  If $I$ acts surjectively on $M$, then @TT "depth(I,M)"@ outputs @TT "infinity"@. This includes the zero module and the unit ideal.
	Example
	  depth(ideal(1_A),A)
      	Text
          This symbol is provided by the package @TT "Depth.m2"@.
///

-----------------------------------------------------------------------------

document {
     Key => {regularSequenceCheck,  
	  (regularSequenceCheck,List,Module),
  	  (regularSequenceCheck,List,Ring),
  	  (regularSequenceCheck,Matrix,Module),
  	  (regularSequenceCheck,Matrix,Ring)
	  },
     Headline => "how much of a list is regular",
     Usage => "regularSequenceCheck(X,A)",
     Inputs => {
	  "X" => {"a ", TO "List", " or ", TO "Matrix"},
	  "A" => {"a ", TO "Ring", " or ", TO "Module"}
	  },
     Outputs => {ZZ},
     Caveat => {TT "regularSequenceCheck", " merely checks the injectivity of the maps in question. 
	  It does not check to see if ", TEX "$XA = A$", "."},
          "Given a list ", TEX "$X$", ", the function ", TT "regularSequenceCheck",
	  " gives an integer indicating how many initial elements of a ", TT "List", " form a regular sequence.",
     EXAMPLE lines ///
     A = ZZ[x_1..x_4]/(x_4^2)	  
     regularSequenceCheck({x_1..x_4},A)	    
     ///,
     PARA {
     	  "This symbol is provided by the package ", TO Depth, "."
     	  }
     }

-----------------------------------------------------------------------------

document {
     Key => {isRegularSequence,
	  (isRegularSequence,List,Ring),
  	  (isRegularSequence,Matrix,Module),
	  (isRegularSequence,List,Module),
	  (isRegularSequence,Matrix,Ring),
       	  (isRegularSequence,Matrix),
       	  (isRegularSequence,List)},
     Headline => "whether a list is regular over a ring or module",
     Usage => "isRegularSequence(X,A) or isRegularSequence(X)",
     Inputs => {
	  "X" => {"a ", TO "List", " or ", TO "Matrix"},
	  "A" => {"a ", TO "Ring", " or ", TO "Module"}
	  },
     Outputs => {Boolean},
          "Given a list ", TEX "$X$", ", the function ", TT "isRegularSequence",
	  " tells if ", TEX "$X$", " forms a regular sequence. If ", TEX "$X$",
	  " consists of homogeneous elements on a homogeneous module over a positively graded
          affine algebra over a field, the general calculation compares Hilbert numerators using the full
          multidegrees. Otherwise the calculation checks successive multiplication maps.
          A nonzero polynomial acts injectively on a submodule of a free module over a polynomial domain.
          In every case the final quotient must be nonzero. An empty sequence is regular
          on a nonzero module. With no ring or module specified, the empty list is evaluated over ",
          TO2 {ZZ, ///$\mathbb{Z}$///}, ".",
        EXAMPLE lines ///
	A = ZZ/2[x, y, z];
	X1 = {x, y*(x-1), z*(x-1)};
	isRegularSequence X1
	X2 = {z*(x-1), y*(x-1), x};
	isRegularSequence X2
	X3 = {1_A, x, y};
	isRegularSequence X3
	///,
      	PARA {
     	     "This symbol is provided by the package ", TO Depth, "."
     	     }
     	}
-----------------------------------------------------------------------------

document {
     Key => {inhomogeneousSystemOfParameters,
	  (inhomogeneousSystemOfParameters,Ideal,Ring),
	  (inhomogeneousSystemOfParameters,Ring),
	  (inhomogeneousSystemOfParameters,Ideal),	  
	  Attempts,
	  Bound,
	  Sparseness,
	  Maximal,
	  [inhomogeneousSystemOfParameters,Attempts],
	  [inhomogeneousSystemOfParameters,Bound],
	  [inhomogeneousSystemOfParameters,Maximal],
	  [inhomogeneousSystemOfParameters,Sparseness]},
     Headline => "generates an inhomogeneous system of parameters",
     Usage => "inhomogeneousSystemOfParameters(I,A)",
     Inputs => {
	  "I" => Ideal,
	  "A" => Ring,
	  Attempts => ZZ => "number of attempts made to generate an inhomogeneous system of parameters",
	  Bound => ZZ => "bound on the absolute values of the sampled integer coordinates of coefficients",
	  Sparseness => RR => {"probability from ", TEX "$0$", " to ", TEX "$1$", " of setting a coefficient to zero before sampling"},
	  Maximal => Boolean => "whether to insist on searching for a maximal inhomogeneous system of parameters"
	  },
     Outputs => {Matrix},
     "The columns are random combinations of the generators of ", TEX "$I$", ".
     Each returned prefix generates an ideal of codimension equal to its length.
     The target is the codimension of the input ideal, including in rings that are
     not Cohen–Macaulay. The search makes at most ", TT "Attempts", " trials.
     With ", TT "Maximal => true", ", an unsuccessful search returns an empty row.
     With ", TT "Maximal => false", ", it returns the longest verified prefix found.
     For a zero-codimensional or unit ideal, the result is an empty row.
     The ring-only form uses the variables at every level of an affine coefficient tower.
     For the random-combination strategy see Chapter 5.5 of W. Vasconcelos' ",
     EM "Computational Methods in Commutative Algebra and Algebraic Geometry", ".",
     EXAMPLE lines ///
     A = ZZ/5051[x, y, z];
     I = ideal (x, x*y, y*z);
     X = inhomogeneousSystemOfParameters(I,A)
     isRegularSequence(X,A)
     ///,
     "Over a fraction field of positive characteristic, trial ", TEX "$j$", " samples integer
     coordinates bounded by ", TT "Bound", " for the constant and the powers up
     to ", TEX "$j$", " of the fraction-field generators.",
     PARA "Here are examples with optional inputs:",
     EXAMPLE lines ///
     A = ZZ/5051[x, y, z];
     I = ideal (x, x*y, y*z);
     inhomogeneousSystemOfParameters(I,A,Attempts=>1,Bound=>100,Sparseness=>.9)
     ///,
     "Here are examples with the optional input ", TT "Maximal => false", ":",
     EXAMPLE lines ///
     x = symbol x; y = symbol y;
     n = 2;
     A = ZZ/101[x_(1,1)..x_(n,n),y_(1,1)..y_(n,n)];
     X = transpose genericMatrix(A,n,n);
     Y = transpose genericMatrix(A,y_(1,1),n,n);
     b = ideal(X*Y - Y*X);
     B = A/b;
     inhomogeneousSystemOfParameters(B,Attempts=>1,Maximal=>false)
     ///,
     PARA {
     	  "This symbol is provided by the package ", TO Depth, "."
     	  }
     }
-----------------------------------------------------------------------------

document {
     Key => {isCM,
	  (isCM,Module),
  	  (isCM,Ring)},
     Headline => "whether a ring or module is Cohen–Macaulay",
     Usage => "isCM(A)",
     Inputs => {
	  "A" => {"a ", TO "Ring", " or ", TO "Module"}
	  },
     Outputs => {TO "Boolean"},
     Caveat => {"This tests whether the depth at the ideal of all variables in the flattened affine presentation
equals the Krull dimension. For positively graded rings and modules this gives the usual graded Cohen–Macaulay test.
For arbitrary affine inputs the test is specific to the vertex. The zero module has infinite depth and gives false."},
        EXAMPLE lines ///
	A = ZZ/2[x,y,z];
	isCM(A)
	A = ZZ/2[x,y]/(x^2,x*y);
	isCM(A)
	A =  ZZ/101[a_1,a_2,b_1,b_2,c_1]/ideal(a_1*b_1,a_2*b_2,b_1*c_1);
	isCM(A)
	///,
      PARA {
     "This symbol is provided by the package ", TO Depth, "."
     }
     }

--=========================================================================--
--=========================================================================--
--=========================================================================--
TEST ///  --- test 12
A = QQ[x,y,z]/ideal(x^2)
m = ideal vars A
assert(depth(m,A) == 2)
depth(ideal(y),A)
-- we don't compute dimensions over ZZ, for now.
-- A = ZZ[x,y]
-- m = ideal vars A
-- depth(m,A)
///

TEST ///  --- test 13
A = ZZ/101[x_1..x_4]
assert(regularSequenceCheck({x_1..x_4},A^1)==4)
///
TEST///  --- test 14
	A = ZZ/2[x,y,z];
	assert(isCM(A) == true)
	A = ZZ/2[x,y]/(x^2,x*y);
	assert(isCM(A) == false)
///
TEST///  --- test 15
     n = 2;
     A = ZZ/101[x_(1,1)..x_(n,n),y_(1,1)..y_(n,n)];
     X = genericMatrix(A,n,n);
     Y = genericMatrix(A,y_(1,1),n,n);
     b = ideal(X*Y - Y*X);
     B = A/b;
     setRandomSeed 0
     F = inhomogeneousSystemOfParameters(B,Attempts=>1,Maximal=>false)
     setRandomSeed 0
     assert(F == inhomogeneousSystemOfParameters(ideal vars B,B,Attempts=>1,Maximal=>false))
     assert(codim ideal F == numcols F)
     assert(numcols inhomogeneousSystemOfParameters(B,Attempts=>100) == dim B)
     assert(depth B == dim B)
     A = ZZ/5051[x, y, z];
     I = ideal (x, x*y, y*z);
     F = inhomogeneousSystemOfParameters(I,A,Attempts=>1,Bound=>100,Sparseness=>.9)
     assert(numcols F == 0 or (numcols F == codim I and codim ideal F == codim I))
     assert(F % I == 0)
///
TEST///  --- test 16
     S = ZZ/101[a,b,c,d]
     ---K = koszulComplex vars S
     ---apply(numgens S, i-> depth coker K.dd_(i+1))

     I = ideal"ab,bc,cd,da"
     assert(codim I == 2)
     setRandomSeed 0
--inhomogeneousSystemOfParameters I
     F = inhomogeneousSystemOfParameters I
     assert(numcols F == 2 and codim ideal F == 2 and F % I == 0)
     --systemOfParameters 
     assert(systemOfParameters(I, Density => .1, Attempts => 1000, Verbose => true) === ideal "ab,cd")
///
TEST///  --- test 17
S = QQ[a..e]
m = ideal gens S
assert(depth (S^1/m) == 0)
assert (depth (S/m) == 0)
assert(depth(S^1/m) == 0)
assert(depth( (S/m)^1) ==0)
///
TEST///  --- test 18
setRandomSeed 0
R = ZZ/101[a,b]/ideal(a*b)
I = ideal(a,b)
J = systemOfParameters I
assert(numgens J == 1 and codim J == 1 and (gens J)%I == 0)
///
TEST///  --- test 19
S = QQ[a..f,x,y]
I = ideal "ax-by,cx-dy,ex-fy"
assert (codim I == 2)
assert(systemOfParameters(I, Seed => ideal "ex-fy") === ideal "ex-fy,ax-by")
///

TEST///
R = QQ[x,y,z]
m = ideal vars R
n = ideal(x-1,y,z)
k = R^1/m
M = R^1 ++ k
assert(depth(m,M) == 0 and depth(n,M) == 3)
assert(depth(n,k) === infinity)
assert(depth(ideal(x-1),R^1/ideal x) === infinity)
assert(depth(R^1/n) === infinity)
assert(depth(R^0) === infinity and depth(m,R^0) === infinity)
assert(depth(ideal x,coker id_(R^1)) === infinity)
assert(not isCM R^0)
assert(depth(ideal(x,y),R^{2,-1}) == 2)
assert(depth(R^1/m^4) == 0)
///

TEST///
scan({QQ,ZZ/101,GF(4)}, k -> (
    assert(depth k == 0 and isCM k);
    assert(depth(k^3) == 0 and depth(ideal(0_k),k^3) == 0);
    assert(depth(k^0) === infinity and depth(ideal(1_k),k^3) === infinity)))
///

TEST///
B = QQ[t]
R = B[t]
p = promote(B_0,R)
q = R_0
U = R^1/ideal p
V = R^1/ideal(p,q)
assert(p != q and depth U == 1 and isCM U)
assert(depth V == 0 and isCM V)
assert(depth(ideal q,U) == 1)
assert(depth(R^{{1,0},{0,-2}}) == 2 and depth(ideal q,R^{{1,0},{0,-2}}) == 1)
///

TEST///
S = QQ[a,b,Degrees=>{0,1}]
M = S^1/ideal(a-1)
assert(depth(ideal(a-1),M) == 0 and depth(ideal(0_S),M) == 0)
A = S/intersect(ideal a,ideal(a-1,b))
assert(isHomogeneous A and depth A == 1 and isCM A)
assert(depth(ideal vars A,A) == 1)
///

TEST ///
R=QQ[x,y,Degrees=>{{1,0},{0,1}}];
assert isRegularSequence({y},R)
assert isRegularSequence matrix{{x,y}}
assert not isRegularSequence({y,y},R)
R=QQ[y,w,z,Degrees=>{{1,-1},{1,-1},{0,1}},Heft=>{2,1}];
M=((R^1/ideal(y-w))**(R^{{0,-1}})) ++ (R^1/ideal(y,z));
assert(regularSequenceCheck({y},M)==0 and not isRegularSequence({y},M))
///

TEST ///
R=ZZ[x];
M=R^1 ++ (R^1/ideal(2_R,x));
assert(regularSequenceCheck({x},M)==0 and not isRegularSequence({x},M))
assert isRegularSequence({2_R},R)
R=QQ[a,b,Degrees=>{1,-1},MonomialOrder=>Lex];
assert isRegularSequence({a,b},R)
S=QQ[s,t]; A=S/ideal(s*(s-1),(s-1)*t);
assert not isRegularSequence({t},A)
use S;
M=S^1/ideal(s-1,t);
assert(regularSequenceCheck({s},M)==1 and not isRegularSequence({s},M))
///

TEST ///
S=QQ[a,b];
assert isRegularSequence({a..b},S)
assert isRegularSequence {a..b}
assert isRegularSequence({},S)
assert isRegularSequence {}
assert isRegularSequence map(S^1,S^0,0)
assert not isRegularSequence({},S^0)
assert not isRegularSequence({a},S^0)
assert not isRegularSequence({1,a},S)
assert not isRegularSequence({0,a},S)
assert not isRegularSequence {1,a}
assert not isRegularSequence {0,a}
assert(regularSequenceCheck({1,a},S)==2)
assert(regularSequenceCheck({},S)==0)
///

TEST ///
R = QQ[x,y,z]/ideal(x*y)
I = ideal vars R
J = systemOfParameters(I,Seed=>ideal z)
assert(codim J == 2 and numgens J == 2 and J_0 == z and (gens J)%I == 0)
assert(systemOfParameters(1,I,Seed=>ideal z) === ideal z)
assert(numgens systemOfParameters(0,I) == 0)
assert(numgens systemOfParameters GF(4) == 0)
assert(try (systemOfParameters(-1,I); false) else true)
assert(try (systemOfParameters(1,ideal(1_R)); false) else true)
assert(try (systemOfParameters(ideal(1_R)); false) else true)
assert(try (systemOfParameters(1,I,Seed=>J); false) else true)
assert(try (systemOfParameters(2,I,Seed=>ideal x); false) else true)
S = QQ[a,b]
H = ideal vars S
J = systemOfParameters(2,H,Seed=>ideal(a^2))
assert(J_0 == a^2 and numgens J == 2 and codim J == 2)
assert(try (systemOfParameters(1,ideal(a),Seed=>ideal b); false) else true)
assert(try (systemOfParameters(1,H,Seed=>1); false) else true)
assert(try (systemOfParameters(1,H,Seed=>ideal z); false) else true)
assert(try (systemOfParameters(1,ideal(a^2+1)); false) else true)
assert(try (systemOfParameters(1,ideal(a^2+1,b)); false) else true)
assert(try (systemOfParameters(1,H,Attempts=>-1); false) else true)
assert(try (systemOfParameters(1,H,Density=>1.1); false) else true)
///

TEST ///
S=ZZ/101[a,b,c,d]; H=ideal(a*b,b*c,c*d^2,a*d);
setRandomSeed 0; probe=random 1000000; setRandomSeed 0;
J=systemOfParameters(H,Density=>.1,Attempts=>1000);
assert(random 1000000==probe);
assert(degrees source gens J=={{2},{2}} and (gens J)%H==0);
assert(codim ideal J_0==1 and codim J==2);
///

TEST ///
R = QQ[a,b,c,d]/ideal(a*b,c*d)
I = ideal vars R
setRandomSeed 0
J = systemOfParameters(1,I,Density=>.3,Attempts=>1)
assert(numgens J == 1 and codim J == 1 and (gens J)%I == 0)
R = QQ[x,y,z]/ideal(x*y,z^3-x^3-y^3)
I = ideal(x,y,z^2)
setRandomSeed 0
J = systemOfParameters I
assert(numgens J == 1 and degree J_0 == {1} and (gens J)%I == 0 and dim(R/J) == 0)
-- The degree-one ideal has positive codimension; do not return z^2 when
-- no random trials were allowed at degree one.
assert(try (systemOfParameters(I,Density=>1,Attempts=>0); false) else true)
///

TEST ///
K = GF(2^2,Variable=>b)
R = K[u,v]/ideal(u*v*(u+v))
setRandomSeed 0
J = systemOfParameters R
assert(numgens J == 1 and codim J == 1 and degree J_0 == {1})
-- Over the prime field the three projective linear forms all vanish on a
-- component. A quadratic parameter lies between the two generator degrees.
R = ZZ/2[x,y,z]/ideal(x*y*(x+y))
I = ideal(x,y,z^3)
setRandomSeed 0
J = systemOfParameters(1,I,Density=>1,Attempts=>100)
assert(numgens J == 1 and codim J == 1 and degree J_0 == {2} and (gens J)%I == 0)
///

TEST ///
-- No random trials: enumerate the projective linear forms over the small
-- field before accepting the available quadratic. A large finite slice
-- triggers an error instead of quietly increasing the parameter degree.
R = ZZ/5[x,y,z]/ideal(x*y,z^3-x^3-y^3)
I = ideal(x,y,z^2)
J = systemOfParameters(I,Density=>1,Attempts=>0)
assert(numgens J == 1 and degree J_0 == {1} and codim J == 1 and (gens J)%I == 0)
S = QQ[a,b]
J = systemOfParameters(ideal(b^2,a))
assert(degrees source gens J == {{1},{2}})
K = GF(4,Variable=>v0)
R = K[u,v]/ideal(u*v*(u+v))
J = systemOfParameters(R,Density=>1,Attempts=>0)
assert(numgens J == 1 and degree J_0 == {1} and codim J == 1)
R = ZZ/1009[x,y,z]/ideal(x*y,z^3-x^3-y^3)
assert(try (systemOfParameters(ideal(x,y,z^2),Density=>1,Attempts=>0); false) else true)
-- The degree-three generating ideal has positive codimension, but its actual
-- degree-three and degree-four components lie in individual minimal primes,
-- and the degree-five component is zero. The first parameter degree is six.
R = QQ[x,y,z,Degrees=>{2,3,7}]/ideal(x*y)
I = ideal vars R
setRandomSeed 0
J = systemOfParameters(1,I,Density=>1,Attempts=>5)
assert(degree J_0 == {6} and codim J == 1 and (gens J)%I == 0)
assert(try (systemOfParameters(1,I,Density=>1,Attempts=>0); false) else true)
///

TEST ///
S=QQ[x,y]; H=ideal vars S; emptyRow=map(S^1,S^0,0);
assert(inhomogeneousSystemOfParameters(S,Attempts=>0)==emptyRow)
assert(inhomogeneousSystemOfParameters(H,Sparseness=>1)==emptyRow)
assert(inhomogeneousSystemOfParameters(H,S,Bound=>0)==emptyRow)
setRandomSeed 3
F=inhomogeneousSystemOfParameters(H,S,Attempts=>1,Sparseness=>0,Maximal=>false)
assert(numcols F==1 and codim ideal F==1 and F%H==0)
setRandomSeed 3
assert(F==inhomogeneousSystemOfParameters(S,Attempts=>1,Sparseness=>0,Maximal=>false))
setRandomSeed 3
assert(F==inhomogeneousSystemOfParameters(H,Attempts=>1,Sparseness=>0,Maximal=>false))
setRandomSeed 3
assert(inhomogeneousSystemOfParameters(H,S,Attempts=>1,Sparseness=>0)==emptyRow)
assert(inhomogeneousSystemOfParameters(ideal(1_S),S)==emptyRow)
assert(inhomogeneousSystemOfParameters(ideal(0_S),S)==emptyRow)
///

TEST ///
R=QQ[x,y,z]/ideal(x^2,x*y);
setRandomSeed 0
F=inhomogeneousSystemOfParameters R;
assert(depth R==1 and numcols F==2 and codim ideal F==2)
assert(codim ideal F_{0}==1)
K=GF(2^2,Variable=>a);
R=K[u,v]/ideal(u*v*(u+v));
setRandomSeed 0
F=inhomogeneousSystemOfParameters(R,Attempts=>20);
assert(numcols F==1 and codim ideal F==1 and isRegularSequence(F,R))
///

TEST ///
S=QQ[x,y]; H=ideal vars S;
assert(try (inhomogeneousSystemOfParameters(H,Attempts=>-1); false) else true)
assert(try (inhomogeneousSystemOfParameters(H,Bound=>-1); false) else true)
assert(try (inhomogeneousSystemOfParameters(H,Sparseness=>2); false) else true)
assert(try (inhomogeneousSystemOfParameters(H,Maximal=>0); false) else true)
assert(try (inhomogeneousSystemOfParameters(H,QQ[t]); false) else true)
///

TEST ///
B=QQ[t]; R=B[t]; inner=promote(B_0,R); outer=R_0;
setRandomSeed 0
F=inhomogeneousSystemOfParameters R;
assert(numcols F==2 and codim ideal F==2 and F%ideal(inner,outer)==0)
J=systemOfParameters R;
assert(numgens J==2 and J==ideal(inner,outer))
///

TEST ///
K=toField(ZZ/2[t]/ideal(t^2+t+1));
R=K[u,v]/ideal(u*v*(u+v));
J=systemOfParameters(R,Density=>1,Attempts=>0);
assert(numgens J==1 and codim J==1 and degree J_0=={1})
setRandomSeed 3
F=inhomogeneousSystemOfParameters R;
assert(numcols F==1 and codim ideal F==1)
///

TEST ///
B=QQ[z]; S=B[x,y,Join=>false]; p=promote(B_0,S);
R=S/ideal(x*y,p^3-x^3-y^3); p=promote(B_0,R);
H=ideal(x,y,p^2);
setRandomSeed 0
J=systemOfParameters H;
assert(ring J === R and numgens J==1 and degree J_0=={1} and codim J==1 and (gens J)%H==0)
assert(try (systemOfParameters(H,Density=>1,Attempts=>0); false) else true)
///

TEST ///
-- Every linear form with coordinates in span_F2{1,t} vanishes on a
-- component of this curve. A parameter exists, for example x+t^2*y.
k=frac(ZZ/2[t]); S=k[x,y]; a=promote(k_0,S);
p=product{x,y,x+y,x+a*y,x+(1+a)*y,a*x+y,a*x+(1+a)*y,(1+a)*x+y,(1+a)*x+a*y};
R=S/ideal p; H=ideal vars R;
assert(codim ideal(R_0+promote(k_0^2,R)*R_1)==1)
setRandomSeed 0;
J=systemOfParameters(H,Density=>1,Attempts=>12);
assert(numgens J==1 and codim J==1 and degree J_0=={1} and (gens J)%H==0)
setRandomSeed 0;
F=inhomogeneousSystemOfParameters(H,Attempts=>12,Bound=>1,Sparseness=>0);
assert(numcols F==1 and codim ideal F==1 and F%H==0)
assert(try (systemOfParameters(H,Density=>1,Attempts=>0); false) else true)
assert(numcols inhomogeneousSystemOfParameters(H,Attempts=>0)==0)
///

TEST///
k=ZZ/2
K=toField(k[t]/ideal(t^2+t+1))
C=K[s]
L=toField(C/ideal(s^2+s+promote(K_0,C)))
T=L[x,y]
a=promote(K_0,T)
R=T/ideal(x*y*(x+y)*(x+a*y)*(x+(1+a)*y))
w=R_0+promote(L_0,R)*R_1
H=ideal w
N=R^1/H
assert(depth R==1 and isCM R and depth(H,R)==1)
assert(isRegularSequence({w},R) and regularSequenceCheck({w,w},R)==1)
assert(not isRegularSequence({R_1},R))
assert(depth N==0 and isCM N and not isCM(R^1 ++ N))
assert(depth(H,R^{3,-2})==1 and depth(H,ideal R_1)==1)
///

TEST ///
k=ZZ/2; B=k[t]; K=toField(B/ideal(t^2+t+1)); C=K[s];
L=toField(C/ideal(s^2+s+promote(K_0,C)));
T=L[u,v,z]; a=promote(K_0,T);
R=T/ideal(u*v*(u+v)*(u+a*v)*(u+(1_T+a)*v)); H=ideal vars R;
(S,f)=flattenRing(R,CoefficientRing=>k,Result=>(Ring,RingMap));
J=systemOfParameters(H,Seed=>ideal R_2,Density=>1,Attempts=>0);
assert(ring J === R and J_0==R_2 and numgens J==2 and codim(f J)==2 and (f gens J)%(f H)==0)
setRandomSeed 0
F=inhomogeneousSystemOfParameters(R,Attempts=>30,Sparseness=>0);
assert(ring F === R and numcols F==2 and (f F)%(f H)==0)
assert(all(numcols F,i -> codim ideal(f F_{0..i})==i+1))
///

TEST ///
S=ZZ/101[x_1..x_9]; G=genericMatrix(S,x_1,3,3); I=minors(2,G); M=module I;
assert(depth(ideal x_1,M)==1 and isRegularSequence({x_1},M))
assert(regularSequenceCheck({x_1},M)==1 and regularSequenceCheck({0_S},M)==0)
assert(regularSequenceCheck({1_S,x_1},M)==2 and not isRegularSequence({1_S},M))
assert(not isRegularSequence({x_1},S^0) and regularSequenceCheck({x_1},S^0)==1)
R=S/I;
assert(depth(ideal R_0,R^{8:-3})==1)
N=R^1 ++ (R^1/(R_0));
assert(depth(ideal R_0,N)==0 and not isRegularSequence({R_0},N))
L={R_0,R_1,R_2};
assert(regularSequenceCheck(L,R^{8:-3})==regularSequenceCheck(L,R^1))
assert(isRegularSequence(L,R^{8:-3})==isRegularSequence(L,R^1))
///

TEST ///
R=QQ[u,v,Degrees=>{0,1}]; M=R^1/ideal(u-1,v); assert(heft R===null)
assert(depth(ideal u,M)==infinity and depth(ideal v,M)==0)
A=QQ[t]; S=A[t,Join=>false]; u=promote(A_0,S); v=S_0; M=S^1/(u);
assert(depth(ideal v,M)==1 and depth(ideal u,M)==0)
///

TEST///
S=ZZ/101[a,b,c,d,e]
M=S^1/ideal(a^2,a*b)
-- The deficiency module is supported on (a,b). It meets the largest
-- components of the first section and misses those of the second and third.
assert(depth((ideal(b,c,d))^2,M)==2)
assert(depth((ideal(c,d,e))^2,M)==3)
assert(depth((ideal(b-1,c,d))^2,M)==3)
N=S^1/ideal(a^2,a*b,a*c)
assert(depth((ideal(c,d,e))^2,N)==2)
///

TEST///
S=ZZ/101[x_1..x_12]
X=genericMatrix(S,x_1,3,4)
M=S^1/minors(3,X)
-- Rank at most two has dimension ten. Rank at most one has dimension six.
assert(depth(minors(2,X),M)==4)
///

TEST ///
S=QQ[a,b,c,d,e]; R=S/ideal(a^2,b^2); M=R^{1,3,-4};
J=ideal(R_2,R_3);
assert(depth R==3 and isCM R and depth M==3)
assert(depth(J,M)==2 and depth(ideal R_0,M)==0)
assert(depth(J,M/ideal R_2)==1 and depth(J,M)==2)
///

TEST ///
-- Compare block selection with one-at-a-time codimension checks. The seed
-- makes some first-degree generators unusable while later blocks qualify.
R=ZZ/101[x_0..x_11]; H=ideal vars R; G=ideal(x_0^2,x_2); c=8;
F=sort(gens trim H,DegreeOrder=>Ascending,MonomialOrder=>Descending);
expected=G;
for i to numcols F-1 do (
    K:=ideal(gens expected | F_{i});
    if codim K == numgens expected+1 then expected=K;
    if numgens expected == c then break);
J=systemOfParameters(c,H,Seed=>G);
assert(gens J == gens expected and (gens J)%H == 0 and codim J == c)
///

TEST ///
-- Recreate each random trial, then certify its prefixes directly. Reusing
-- the same random seed compares the actual columns, including any zeros
-- removed by compression, independently of the optimized certificate.
checkTrial = (H,seed,sparse) -> (
    A:=ring H; f:=gens H; c:=codim H;
    setRandomSeed seed;
    row:=compress(f * matrix randomMutableMatrix(numcols f,c,sparse,1));
    n:=0;
    for i to numcols row-1 do
        if codim ideal row_{0..i} == i+1 then n=n+1 else break;
    expected:=row_(take(toList(0..numcols row-1),n));
    setRandomSeed seed;
    result:=inhomogeneousSystemOfParameters(H,A,Attempts=>1,Sparseness=>sparse,Maximal=>false);
    assert(result == expected);
    setRandomSeed seed;
    full:=inhomogeneousSystemOfParameters(H,A,Attempts=>1,Sparseness=>sparse,Maximal=>true);
    assert(if n == c then full == expected else numcols full == 0));
-- Equal-degree parameters in a non-equidimensional ring.
S=ZZ/5[x,y,z]; A=S/intersect(ideal x,ideal(y,z));
checkTrial(ideal(A_0+A_1,A_2),3,0.);
-- A dependent early prefix followed by a later height increase.
S=ZZ/5[x_0..x_5]; A=S/ideal(x_0*x_1);
checkTrial(ideal vars A,5,.65);
-- The full row can reach height three while its first two columns have
-- height one. The graded certificate must not apply to this affine input.
S=QQ[x,y,z];
checkTrial(ideal((1-x)*y,(1-x)*z,x),10,.35);
///

TEST///
S=QQ[x,y,z,w,Degrees=>{0,1,1,1}]
h=(1-x)*y
g=(1-x)*z
H=ideal(h,g,x)
heights=J->apply(numgens J,i->codim ideal(gens J)_{0..i})
assert(isHomogeneous H and heights H=={1,1,3})
A=systemOfParameters(3,H)
assert(A==H and heights A=={1,2,3})
Q=ideal(x,h,g)
assert(systemOfParameters(3,H,Seed=>Q)===Q)
T=H+ideal w
assert(try (systemOfParameters(3,H,Seed=>H); false) else true)
assert(try (systemOfParameters(4,T,Seed=>H); false) else true)
F=systemOfParameters(4,T,Seed=>Q)
assert((gens F)_{0..2}==gens Q and heights F=={1,2,3,4})
///

TEST ///
S=ZZ/101[x_1..x_10];
A=ideal(x_1,x_2,x_3,x_4); B=ideal(x_5,x_6,x_7,x_8);
M=S^1/intersect(A,B); H=ideal(x_1,x_2,x_5,x_6,x_9,x_10);
-- The two extra variables are regular. In the remaining four-generated
-- ideal a sum from the two components is regular, and depth at the vertex is one.
assert(depth(H^2,M)==3 and depth(H^3,M)==3)
-- The same coordinate ideal is fixed under this change of variables, which
-- introduces x_9 and x_10 into the module relations.
A=ideal(x_1+x_9,x_2+x_10,x_3,x_4); B=ideal(x_5+x_9,x_6+x_10,x_7,x_8);
assert(depth(H^2,S^1/intersect(A,B))==3)
N=S^1/(ideal(x_1)*ideal(x_1,x_2,x_3,x_4));
assert(depth(ideal(x_6^2+x_7,x_8*x_9+1),N)==2)
assert(depth(ideal(x_2^2,x_6^3,x_7^2),N)==2)
-- Leading terms of a general ideal must not stand in for its radical.
T=QQ[a,b,c]; L=T^1/ideal(a^2,a*b);
assert(depth(ideal(a+c,b),L)==1 and depth(ideal(a,b),L)==0)
///


TEST ///
-- Mix the target basis to hide the direct sum in the presentation. The
-- codimension-three summand supplies the middle Ext support at the first
-- ideal. An affine translate misses that support.
S=ZZ/101[x_0..x_12,Degrees=>apply(13,i->if even i then {1,0} else {0,1})];
A=apply(13,i->if i<11 then S_i+S_(i+2) else S_i);
P=presentation directSum{S^1/ideal(A#0),S^1/ideal take(drop(A,1),3),S^1/ideal take(drop(A,4),6)};
M=coker(matrix{{1_S,1,1},{0,1,1},{1,1,0}}*P);
J=ideal(A#1,A#2,A#3,A#10,A#11);
H=ideal(A#1-1,A#2,A#3,A#10,A#11);
assert(isHomogeneous M and depth(J^2,M)==2 and depth(H^2,M)==5)
///

TEST ///
-- The affine presentation forces the direct cohomology calculation.
S=QQ[x_0..x_9,Degrees=>apply(10,i->apply(3,j->if i%3==j then 1 else 0))];
a=x_0-1; M=S^1/ideal(a^2,a*x_1,a*x_2,a*x_3);
J=ideal(x_3+x_6,x_4+x_7,x_5+x_8);
assert(not isHomogeneous M and depth(J^2,M)==3)
assert(depth(J,M ++ S^0)==3 and depth(J,M ++ S^1/J)==0)
S=QQ[u,v,w,Degrees=>{{1,0},{-1,0},{0,1}},MonomialOrder=>Lex];
N=(S^{{2,-3}})/ideal(u*v-1,w);
assert(heft S===null and depth N===infinity and depth(ideal(u-1,w),N)==1)
///

TEST ///
-- In the Cox bigrading, the irrelevant ideal and the vertex have different
-- grades on this shifted module with an embedded component.
S=ZZ/101[z_0..z_11,Degrees=>join(toList(6:{1,0}),toList(6:{0,1}))];
X=ideal(z_0..z_5); Y=ideal(z_6..z_11);
M=S^{{-2,3}}/(z_0*ideal(z_0,z_1,z_2,z_6,z_7,z_8));
assert(depth(X*Y,M)==3 and depth M==6)
///

TEST ///
-- Neither x nor y cuts dimension in these incomparable degrees. Their
-- nonzero homogeneous multiples xu and yv can be added in degree (1,1).
S=QQ[x,y,u,v,w,Degrees=>{{1,0},{0,1},{0,1},{1,0},{0,2}}];
R=S/ideal(x*y); H=ideal(R_0,R_1,R_4); G=ideal R_4;
setRandomSeed 0; J=systemOfParameters(2,H,Seed=>G);
assert(numgens J==2 and J_0==R_4 and degree J_1=={1,1});
assert((gens J)%H==0 and all(flatten entries gens J,isHomogeneous));
assert(codim ideal J_0==1 and codim J==2);
assert(numgens systemOfParameters(0,H)==0);
assert(try (systemOfParameters(1,ideal(1_R)); false) else true);
-- A grading obtained by forgetting a coordinate would erroneously admit
-- x+y as a parameter. The actual multigrading rules out both that seed
-- and every nonzero homogeneous element of positive degree on these axes.
S=QQ[x,y,Degrees=>{{1,0},{0,1}}]; A=S/ideal(x*y); H=ideal vars A;
assert(try (systemOfParameters(1,H,Seed=>ideal(A_0+A_1)); false) else true);
assert(try (systemOfParameters(H,Density=>1.,Attempts=>0); false) else true)
///

TEST ///
-- A common multiple can occur strictly beyond every generator degree.
S=QQ[x,y,z,Degrees=>{{2,0},{3,0},{0,1}}]; R=S/ideal(x*y,z^2);
H=ideal vars R; J=systemOfParameters(H,Density=>1.,Attempts=>0);
assert(numgens J==1 and degree J_0=={6,0} and isHomogeneous J_0 and codim J==1 and (gens J)%H==0);
-- Conversely a parameter may use a very high power at a generator degree
-- already in the input. Explore this full finite component first.
S=QQ[x,y,z,Degrees=>{{1,0},{300,0},{0,1}}]; R=S/ideal(x*y,z^2);
H=ideal(R_0,R_1); J=systemOfParameters(H,Density=>1.,Attempts=>0);
assert(degree J_0=={300,0} and isHomogeneous J_0 and codim J==1 and (gens J)%H==0)
///

TEST ///
-- Over F4 a linear parameter exists only outside the prime subfield.
K=GF(4,Variable=>b); S=K[x,y,z,Degrees=>{{1,0},{1,0},{0,1}}];
R=S/ideal(x*y*(x+y),z^2); H=ideal(R_0,R_1);
J=systemOfParameters(H,Density=>1.,Attempts=>0);
assert(degree J_0=={1,0} and codim J==1 and (gens J)%H==0 and isHomogeneous J_0);
-- Over F2 all three linear forms vanish on a component, but a degree-(2,0)
-- form cuts dimension. No random trial is needed in these small spans.
S=ZZ/2[x,y,z,Degrees=>{{1,0},{1,0},{0,1}}]; R=S/ideal(x*y*(x+y),z^2); H=ideal(R_0,R_1);
J=systemOfParameters(H,Density=>1.,Attempts=>0);
assert(degree J_0=={2,0} and codim J==1 and (gens J)%H==0 and isHomogeneous J_0)
///

TEST ///
-- Opposite weights give infinite degree slices. Multiplying a bounded
-- set of actual ring elements still finds a multihomogeneous parameter.
S=QQ[x,y,u,v,Degrees=>{{1,0},{-1,0},{-1,0},{0,1}},MonomialOrder=>Lex];
R=S/ideal(x*y); assert(heft R===null); H=ideal(R_0,R_1);
J=systemOfParameters(H,Density=>1.,Attempts=>0);
assert(numgens J==1 and isHomogeneous J_0 and codim J==1 and (gens J)%H==0)
///

TEST ///
-- The degree-zero idempotent removes a whole component and raises height by
-- two. Its homogeneous multiples can instead raise height one at a time.
S=ZZ/5[a,b,c,Degrees=>{{0,0},{1,0},{0,1}}];
R=S/intersect(ideal a,ideal(a-1,b,c)); H=ideal(R_0-1);
assert(codim H==2 and numgens H==1);
J=systemOfParameters(H,Density=>1.,Attempts=>0);
assert(numgens J==2 and (gens J)%H==0 and all(flatten entries gens J,isHomogeneous));
assert(codim ideal J_0==1 and codim J==2)
///

TEST ///
-- A free variable of degree zero makes the components infinite. With
-- positive Attempts, the trial still uses literal coefficient-field scalars.
scan({QQ,GF(4,Variable=>b)},k -> (
    S:=k[a,x,y,z,Degrees=>{{0,0},{1,0},{1,0},{0,1}}];
    P:=if char k==2 then x*y*(x+y) else x*y;
    R:=S/ideal(P,z^2); H:=ideal(R_1,R_2); assert(heft R===null);
    setRandomSeed 0; J:=systemOfParameters H;
    assert(numgens J==1 and degree J_0=={1,0} and isHomogeneous J_0 and codim J==1);
    assert(sub(J_0,{R_0=>0_R}) == J_0 and (gens J)%H==0)));
-- The inner coefficient ring and outer polynomial ring have different
-- grading ranks. Returned forms are checked in the original ring.
B=QQ[t]; S=B[x,y,u,v,Degrees=>{{1,0},{0,1},{0,1},{1,0}}]; R=S/ideal(x*y);
H=ideal(R_0,R_1); setRandomSeed 0; J=systemOfParameters H;
assert(degreeLength R==3 and ring J===R and degree J_0==degree(R_0*R_2));
assert(isHomogeneous J_0 and (gens J)%H==0 and codim J==1)
///

TEST ///
-- Sample scalars in the outer declared field even though its transported
-- presentation encodes the extension generators as degree-zero variables.
k=ZZ/2; B=k[t]; K=toField(B/ideal(t^2+t+1));
C=K[s]; L=toField(C/ideal(s^2+s+promote(K_0,C)));
scan({{0,0},{0,1}},ad -> (
    T:=L[vars(0..3),Degrees=>{ad,{1,0},{1,0},{0,1}}]; aa:=promote(K_0,T);
    x:=T_1; y:=T_2; p:=x*y*(x+y)*(x+aa*y)*(x+(1+aa)*y); R:=T/ideal(p,T_3^2);
    H:=ideal(R_1,R_2); (SF,ff):=flattenRing(R,CoefficientRing=>k,Result=>(Ring,RingMap));
    scan({0,100},n -> (
        setRandomSeed 0;
        J:=systemOfParameters(H,Density=>1.,Attempts=>n);
        assert(ring J===R and numgens J==1 and degree J_0==degree R_1 and isHomogeneous J_0);
        assert(codim ff J==1 and (ff gens J)%(ff H)==0);
        assert(sub(ff(J_0),{ff(R_0)=>0_SF}) == ff(J_0))))));
///

TEST ///
-- Both fibers drop by three dimensions. An embedded summand at the
-- vertex prevents regularity in the second presentation.
setRandomSeed 0;
S=ZZ/101[x_1..x_8]; fs=apply(4,i->random(2,S)); U=S^1/ideal fs#0;
J=ideal(x_6,x_7,x_8); A=matrix{{1_S,1},{1,0}};
M=coker(A*presentation(U ++ S^1/ideal fs));
N=coker(A*presentation(U ++ S^1/ideal vars S));
assert(dim M-dim(M/J)==3 and dim N-dim(N/J)==3)
assert(depth(J,M)==3 and depth(J,N)==0)
///

TEST ///
-- Recover systems whose first greedy choice has no homogeneous extension.
scan({QQ,ZZ/3}, k -> (
    S:=k[a,b,c,d,Degrees=>{{1,0},{0,1},{1,0},{0,1}},MonomialOrder=>Lex];
    R:=S/ideal(S_0*S_1,S_0*S_2); H:=ideal(R_0,R_1,R_2);
    J:=systemOfParameters(2,H,Attempts=>0,Density=>1);
    assert(numgens J==2 and codim J==2 and codim ideal J_0==1 and isHomogeneous gens J and (gens J)%H==0);
    S=k[a,b,c,d,Degrees=>{{1,0},{-1,0},{0,0},{0,1}},MonomialOrder=>Lex];
    H=ideal(S_0*S_1,S_0*S_2,S_1*S_2); J=systemOfParameters(2,H,Attempts=>0,Density=>1);
    assert(numgens J==2 and codim J==2 and codim ideal J_0==1 and isHomogeneous gens J and (gens J)%H==0);
    -- A quadratic generator and a two-term combination of ordinary degree at
    -- most three suffice despite the infinitely many equal-degree multiples.
    assert all(flatten entries gens J,h -> size h <= 2 and all(exponents h,v -> sum v <= 3))))
///

TEST ///
-- Retain the supplied parameter while replacing two internally chosen entries.
scan({QQ,ZZ/3}, k -> (
    D:={{1,0,0,0,0},{0,1,0,0,0},{1,0,0,0,0},{0,0,1,0,0},{0,0,0,1,0},{0,0,1,0,0},{0,0,0,0,1}};
    S:=k[a,b,c,x,y,z,w,Degrees=>D,MonomialOrder=>Lex];
    R:=S/ideal(S_0*S_1,S_0*S_2,S_3*S_4,S_3*S_5);
    H:=ideal vars R; seed:=ideal R_6;
    J:=systemOfParameters(5,H,Seed=>seed,Attempts=>0,Density=>1);
    assert(numgens J==5 and J_0==seed_0 and isHomogeneous gens J and (gens J)%H==0);
    assert all(5,i->codim ideal(gens J)_{0..i}==i+1)))
///

TEST ///
-- Distinguish an obstruction to this seed from exhaustion in a reachable degree.
S=QQ[a,b,c,d,Degrees=>{{1,0},{-1,0},{0,0},{0,1}},MonomialOrder=>Lex];
H=ideal(a*b,a*c,b*c); G=ideal(a*b);
t=capture "systemOfParameters(2,H,Seed=>G,Density=>1,Attempts=>0)";
assert(t#0 and match("no multihomogeneous parameter system.*projected weight",t#1));
S=QQ[x,y,w,Degrees=>{{101,0},{103,0},{0,1}}]; R=S/ideal(x*y);
H=ideal vars R; G=ideal R_2; h=R_0^103+R_1^101;
assert(isHomogeneous h and h%H==0 and codim G==1 and codim(G+ideal h)==2);
t=capture "systemOfParameters(2,H,Seed=>G,Density=>1,Attempts=>0)";
assert(t#0 and match("within the search budget",t#1))
///

TEST ///
-- With both loci of codimension one, two slots suffice and three do not.
D=join(toList(3:{1,1}),{{-1,1},{1,1}},toList(3:{-1,1}));
S=QQ[x_0..x_7,Degrees=>D];
R=S/(ideal(gens S)_{0..3} * ideal(gens S)_{4..7});
H=ideal vars R;
t=capture "systemOfParameters(3,H,Attempts=>0,Density=>1)";
assert(t#0 and match("locus codimensions [{]1, 1[}]",t#1));
J=systemOfParameters(2,H,Attempts=>0,Density=>1);
assert(numgens J==2 and isHomogeneous gens J and (gens J)%H==0
    and codim ideal J_0==1 and codim J==2)
///

TEST ///
-- A finite-length module on the translated point intersects its own ideal.
R=QQ[x,y,z]/(x*y); J=ideal(x-1,y,z); M=R^1/J;
assert(depth(J,M)==0 and depth(ideal(x,y,z),M)==infinity)
assert(depth(J,R^0)==infinity and depth(ideal(1_R),M)==infinity)
-- Shifts change the presentation degrees but preserve its scalar relations.
N=R^{-3}/ideal(x,z);
assert(depth(ideal(x,z),N)==0 and depth(ideal z,N)==0)
assert(depth(ideal(x,y),N)==1 and depth(ideal(1_R),N)==infinity)
-- A scalar in a multirow relation need not kill the represented module.
N=coker matrix{{z},{1_R},{0_R}};
assert(depth(ideal z,N)==1)
N=subquotient(matrix{{1_R},{0_R}},matrix{{z},{1_R}});
assert(depth(ideal z,N)==1)
B=QQ[t]; A=B[t]; p=promote(B_0,A); q=A_0;
M=A^1/ideal(p,q);
assert(depth(ideal p,M)==0 and depth(ideal q,M)==0)
N=A^1/ideal p;
assert(depth(ideal p,N)==0 and depth(ideal q,N)==1)
///


TEST ///
-- The seed order is fixed, even when the degree scan reorders the other generators.
S=QQ[a,b,c,d,Degrees=>{{1,0},{0,1},{1,0},{0,1}},MonomialOrder=>Lex];
H=ideal(a,b,c);
J=systemOfParameters(3,H,Seed=>ideal a,Attempts=>0);
assert(first entries gens J=={a,c,b});
-- With a signed grading each subset of this full-height monomial list has full height.
S=QQ[a,b,c,d,Degrees=>{{1,0},{-1,0},{0,0},{0,1}},MonomialOrder=>Lex];
H=ideal(a,b,c); G=ideal(b,a);
J=systemOfParameters(3,H,Seed=>G,Attempts=>0);
assert(first entries gens J=={b,a,c});
assert(systemOfParameters(2,H,Seed=>G)===G);
-- An equivalent trimmed generator cannot replace a prescribed entry.
H=ideal(2*a,b,c);
J=systemOfParameters(3,H,Seed=>ideal(2*a),Attempts=>0);
assert(J_0==2*a and numgens J==3 and all(3,i->codim ideal(gens J)_{0..i}==i+1));
-- These homogeneous equations vanish at the origin but the second prefix loses height.
S=QQ[x,y,z,Degrees=>{{0,0},{1,0},{0,0}},MonomialOrder=>Lex];
H=ideal(x*(x-1),(x-1)*y,x+(x-1)*z);
assert(isHomogeneous gens H and apply(3,i->codim ideal(gens H)_{0..i})=={1,1,3});
assert(try (systemOfParameters(3,H,Seed=>H); false) else true)
///

end--

restart
uninstallPackage "Depth"
restart
installPackage "Depth"
check Depth

viewHelp Depth


