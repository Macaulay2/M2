newPackage(
	"SchurComplexes",
	Version => "1.2.5",
	Date => "November 29, 2026",
    	Authors => {
	    {Name => "Michael K. Brown", 
		  Email => "mkb0096@auburn.edu",
		  HomePage => "http://webhome.auburn.edu/~mkb0096/"},
	    {Name => "Amy Huang", 
		  Email => "hhuang235@tamu.edu",
		  HomePage => "https://artsci.tamu.edu/mathematics/contact/profiles/hang-huang.html"},
	    {Name => "Robert Laudone", 
		  Email => "robert.laudone@gmail.com", 
		  HomePage => "https://sites.google.com/view/robert-p-laudone"},
	    {Name => "Michael Perlman", 
		  Email => "mperlman@ua.edu",
		  HomePage => "https://sites.google.com/view/michaelperlman"},
	    {Name => "Claudiu Raicu", 
		  Email => "craicu@nd.edu", 
		  HomePage => "https://academicweb.nd.edu/~craicu/"},
	    {Name => "Steven V Sam",
		  Email => "ssam@ucsd.edu",
		  HomePage => "https://mathweb.ucsd.edu/~ssam/"},
	    {Name => "Joao Pedro Santos"}
	    },
    	Headline => "Schur functors of complexes",
	Keywords => {"Representation Theory", "Homological Algebra"},
    PackageExports => {"Complexes"},
	Certification => {
	     "journal name" => "Journal of Software for Algebra and Geometry",
	     "journal URI" => "https://msp.org/jsag/",
	     "article title" => "Computing Schur complexes",
	     "acceptance date" => "21 August 2019",
	     "published article URI" => "https://msp.org/jsag/2019/9-2/p02.xhtml",
	     "published article DOI" => "10.2140/jsag.2019.9.111",
	     "published code URI" => "https://msp.org/jsag/2019/9-2/jsag-v9-n2-x02-SchurComplexes.m2",
	     "release at publication" => "61384b8d76f8bfef42010911dae401d24bcc6ebe",	    -- git commit number in hex
	     "version at publication" => "1.1",
	     "volume number" => "9",
	     "volume URI" => "https://msp.org/jsag/2019/9-2/"
	     }
    	)

export {"straightenTableau", "schurComplex"}

importFrom(Core, {"raw", "rawSparseMatrix2"})

-- Trailing rows of length zero do not contribute boxes to a Young diagram.
tableauShape = parts -> (
    rows := #parts;
    while rows > 0 and parts#(rows-1) == 0 do rows = rows-1;
    new Partition from (if rows == #parts then parts else take(parts,rows))
    )

-- Visit standard tableaux in row-major basis order. Freeze each column when
-- its bottom entry is assigned, so every completion below that node shares
-- the same immutable word. Per-letter degrees and optional twists use
-- the ordered alphabet -m,...,-1,1,...,n.
scanStandardColumns = (lambda,m,n,letterDegrees,letterTwists,emit) -> (
    if #lambda > n and lambda#n > m then return;
    heights := conjugate lambda;
    columns := apply(toList heights,h -> new MutableList from toList(h:0));
    finished := new MutableList from toList(#heights:null);
    pool := new MutableHashTable;
    labels := toList(-m..-1) | toList(1..n);
    boxes := flatten for r from 0 to #lambda-1 list
        for j from 0 to lambda#r-1 list (j,r,r+1 == heights#j);
    -- Repeated weights along the enumeration tree share the same multidegree.
    addTwist := if letterTwists =!= null then apply(letterTwists,delta ->
        memoize(d -> d+delta));
    visit := null;
    visit = (k,g,d) -> (
        if k == #boxes then return emit(toList finished,g,d);
        (j,r,bottom) := boxes#k;
        word := columns#j;
        left := if j==0 then -m-1 else columns#(j-1)#r;
        above := if r==0 then -m-1 else word#(r-1);
        -- Odd labels may repeat down columns, and even labels across rows.
        lo := max(-m,left + (if left<0 then 1 else 0),above + (if above>0 then 1 else 0));
        firstDigit := if lo<=0 then lo+m else lo+m-1;
        for a from firstDigit to #labels-1 do (
            word#r = labels#a;
            if bottom then (
                W := toList word;
                finished#j = pool#W ??= W);
            visit(k+1,g + letterDegrees#a,if letterTwists === null then null else (addTwist#a)(d))));
    startTwist := if letterTwists === null then null else 0*first letterTwists;
    visit(0,0,startTwist)
    )

standardColumnTableaux = (lambda,m,n) -> (
    result := new MutableList;
    scanStandardColumns(lambda,m,n,toList((m+n):0),null,
        (T,g,d) -> result#(#result) = T);
    result)

-- Return the standard tableaux with odd labels -m,...,-1 and even labels
-- 1,...,n in the one-based (column,row) hash-table representation.
standardZ2Tableaux = method();
standardZ2Tableaux(Partition, ZZ, ZZ) := (lambda,m,n) ->
    new MutableList from apply(toList standardColumnTableaux(lambda,m,n),columnsTableau)


-- Input: 
-- integers m and n encoding the admissible entries in the tableau.
--
-- a List lT = {lambda, T}, where T is a HashTable representing a Z/2-graded tableau
-- (with possible entries governed by the integers m and n, as described in the description
-- of the method standardZ2Tableaux), and lambda is a Partition encoding the shape of T; 
--
-- a Hashtable D encoding the differential of a bounded complex F of finite rank free
-- modules. The keys of D are positive (resp. negative) integers representing labels of even 
-- (resp. odd) degree basis elements of the complex F, and the values of D 
-- are lists of pairs of the form {integer, ring element}, where the integer indicates a 
-- basis element of F, and the ring element is the coefficient on that basis element.
--
-- Output: A HashTable whose keys are standard Z/2-graded tableaux, represented by HashTables, and whose values are elements
-- of a ring. This is the result of applying the differential in the Schur complex S_{lambda}(F) to the tableau T. 
-- The result is written in terms of the basis of the Schur complex given by standard tableaux. The keys of the HashTable
-- are the basis elements which appear in the linear combination, and the values are the coefficients.
--
-- Note: to compute the differential in a Schur complex, we embed it in a tensor complex and use the usual 
-- formula for the differential on a tensor product of complexes. In particular, this involves embedding a divided
-- power in a tensor power, and this makes computing the value of a tableau under the differential slightly subtle. 
-- For instance, this is the reason we must keep track of the number of "odd elements" 
-- in each column of the tableau T and multiply by a certain extra "divided power coefficient" when applying 
-- the differential in the method below. Example 2.3 in the companion paper to this package illustrates this subtlety. 

tableauxDiff = method()
tableauxDiff(HashTable, Partition, HashTable, Function) := (T, heights, D, straighten) -> (
    -- Preserve the callback convention: the substituted column is still unsorted.
    substitutions := makeSubstitutions(D,w -> (1,w),#heights,c -> c);
    ringDifferentialColumn(tableauColumns(T,heights),substitutions,
        (U,j) -> pairs straighten(columnsTableau U,j+1))
    )

tableauxDiff(ZZ, ZZ, List, HashTable) := (m,n,lT,D) -> (
    lambda := lT#0;
    tableauxDiff(lT#1,conjugate lambda,D,makeStraightener lambda)
    )

--Input: 
--a List Lambda which encodes a partition;
--
--a bounded complex F of finite rank free modules over some commutative ring. 
--
--Output: 
--The Schur complex of F. The empty partition gives the tensor unit.
schurComplex = (Lambda,F) ->
(
    lambda := tableauShape Lambda;
    R := ring(F);
    if #lambda == 0 then return complex R^1;
    m0 := min(F);
    m1 := max(F);
    evenSpots := select(m0..m1, even);
    oddSpots := select(m0..m1, odd);
    evengen := flatten for i in evenSpots list for j from 1 to numgens F_i list (i,j);
    n := #evengen; --number of even variables
    oddgen := flatten for i in oddSpots list for j from 1 to numgens F_i list (i,j);
    m := #oddgen;  --number of odd variables
    evenInternalDegrees := flatten for i in evenSpots list degrees F_i;
    oddInternalDegrees := flatten for i in oddSpots list degrees F_i;
    inversehash := new HashTable from --computes the map that associates a label to a generator of F
         (for i from 1 to n list evengen#(i-1) => i) | 
	 (for i from 1 to m list oddgen#(i-1) => -i);
    D := new HashTable from flatten for i from m0+1 to m1 list (
        d := F.dd_i;
        if d == 0 then continue;
        for j from 1 to numgens F_i list (
            terms := for r from 1 to numgens F_(i-1) list (
                c := d_(r-1,j-1);
                if c != 0 then (inversehash#(i-1,r),c) else continue
                );
            if #terms > 0 then inversehash#(i,j) => terms else continue
            )
        );
    if m+n == 0 then return complex R^0;
    -- Match the signed label order used by the tableau enumeration.
    letterDegrees := apply((reverse oddgen) | evengen,p -> p#0);
    basisDegrees := (reverse oddInternalDegrees) | evenInternalDegrees;
    weight := sum toList lambda;
    commonTwist := if same basisDegrees then -weight*first basisDegrees else null;
    -- For two adjacent terms, a tableau of degree g uses g-weight*m0
    -- letters from the upper term. Uniform shifts then give its twist directly.
    affine := commonTwist === null and m1 == m0+1 and numgens F_m0 > 0 and numgens F_m1 > 0
        and same degrees F_m0 and same degrees F_m1;
    lowerTwist := if affine then -weight*first degrees F_m0;
    stepTwist := if affine then first degrees F_m0 - first degrees F_m1;
    letterTwists := if commonTwist =!= null or affine then null else apply(basisDegrees,d -> -d);
    groups := new MutableHashTable;
    twistsByDegree := new MutableHashTable;
    scanStandardColumns(lambda,m,n,letterDegrees,letterTwists,(T,g,d) -> (
        if not groups#?g then (
            groups#g = new MutableList;
            if letterTwists =!= null then twistsByDegree#g = new MutableList);
        bucket := groups#g;
        i := #bucket;
        bucket#i = T;
        if letterTwists =!= null then twistsByDegree#g#i = d));
    if #groups > 0 then (
        n0 := min keys groups;
        n1 := max keys groups;
        tabsByDegree := for g from n0 to n1 list if groups#?g then toList groups#g else {};
        componentList := for g from n0 to n1 list (
            twists := if not groups#?g then {} else if commonTwist =!= null then toList(#(groups#g):commonTwist)
                else if affine then toList(#(groups#g):(lowerTwist+(g-weight*m0)*stepTwist))
                else toList twistsByDegree#g;
            R^twists);
        -- The modules and basis lists now hold everything the differential needs.
        groups = twistsByDegree = null;
        if #D == 0 then return complex(componentList,Base => n0);
        if #componentList == 1 then return (complex componentList#0)[-n0];
        pairRelation := if lambda#0 > 2 then makePairRelation() else columnRelation;
        newReducer := columnReducerWithRelations(lambda,pairRelation);
        exact := precision R === infinity;
        encode := if exact then c -> raw promote(c,R) else c -> c;
        substitutions := makeSubstitutions(D,colsign,lambda#0,encode);
        if exact and #lambda > 1 and lambda#0 > 2 then
            substitutions = factorSubstitutions(lambda,substitutions,pairRelation);
        C := complex for i from 0 to #componentList-2 list (
            rows := tabsByDegree#i;
            cols := tabsByDegree#(i+1);
            if #rows == 0 or #cols == 0 then map(componentList#i,componentList#(i+1),0)
            else (
                -- Full reductions are local to this degree; adjacent-column relations are shared.
                reduceTableau := newReducer(rows);
                if exact then sparseDifferential(
                    componentList#i,componentList#(i+1),cols,substitutions,reduceTableau)
                else (
                    -- Preserve the order of floating-point sums.
                    entries := flatten for b from 0 to #cols-1 list (
                        image := ringDifferentialColumn(cols#b,substitutions,reduceTableau);
                        for r in keys image list if image#r != 0 then (r,b) => image#r else continue);
                    map(componentList#i,componentList#(i+1),entries))
                )
            );
        C[-n0]
	)
    else complex R^0
)




    


--Input:
--a HashTable T encoding a Z/2-graded tableau. We are thinking of T as an element of a Schur complex S_lambda(F)
--of some complex F with respect to some partition lambda.
--
--Lists evengen and oddgen of pairs of integers (i, j). Here, we've chosen a basis of each component F_i of our
--complex F, and the pair (i, j) corresponds to the j-th basis element of F_i.
--
--Output:
--an integer, the homological degree of T in the Schur complex S_lambda(F).
homologicalDegree = method();
homologicalDegree(HashTable,List,List) := (T,evengen,oddgen) -> sum for b in keys T list (
         x := T#b;
     	 if x>0 then (evengen#(x-1))_0 else (oddgen#(-x-1))_0
	 )

--Input:
--a HashTable T encoding a Z/2-graded tableau, and list evenDegs (resp. oddDegs) that gives the internal degrees of the
--basis elements of a free complex F in even (resp. odd) homological degree
--
--Output:
--an integer, the degree of the basis element of the schurComplex of F corresponding to the tableau T. 
tableauInternalDegree = method();
tableauInternalDegree(HashTable, List, List) := (T, evenDegs, oddDegs) -> (
    L := apply(keys T, i ->
	if (T#i) > 0 then evenDegs_(T#i - 1) else oddDegs_(-(T#i) - 1)
	);
    sum L
    )

------Straightening algorithm

--Inputs: U= List, V= permutation represented as a list. Outputs: sign of the induced permutation on the unmarked elements of U.
sgn = (U,V)-> (
    n:=#U;
    answer:=1;
    for i from 0 to n-2 do (
	for j from i+1 to n-1 do (
	    if U_(V_i)<0 and U_(V_j)<0 then answer=answer
	    else if U_(V_i) > U_(V_j) then answer = -answer;
	    );
	);
    answer
    )



--Inputs: T=Tableau, X=pair of subsets that we use to permute entries in col1 and col2, row1 is cutoff for computing places to permute in first column i.e. we permute down from row 1, we permute up from row2 in the second column. 
--Output: Permuted tableau.
permutedTableau= (T,X,row1, row2, col1,lengthcol1,L)-> (
    T1:=new MutableHashTable from T;
    for i from row1 to lengthcol1 do T1#(col1,i)=L_((X_0)_(i-row1));
    for i from 1 to row2 do T1#(col1+1,i)=L_((X_1)_(i-1));
    new HashTable from T1
    )
    
   
    


-- Sign of sorting distinct labels, or zero for a repeated alternating label.
alternatingSign := (word,ordered) -> (
    if #word < 2 then return 1;
    ranks := hashTable for i from 0 to #ordered-1 list ordered#i => i;
    if #ranks < #word then return 0;
    if word === ordered then return 1;
    perm := new MutableList from apply(word,a -> ranks#a);
    sign := 1;
    for i from 0 to #perm-1 do while perm#i != i do (
        j := perm#i;
        perm#i = perm#j;
        perm#j = j;
        sign = -sign);
    sign)

-- Column exchange signs are negative except between two odd labels.
colsign = word -> (
    n := #word;
    if n < 2 then return (1,word);
    if n == 2 then (
        a := word#0; b := word#1;
        if a <= b then return (if a == b and a > 0 then 0 else 1,word);
        return (if a < 0 then 1 else -1,{b,a}));
    -- Short columns avoid the allocation of a permutation and a rank table.
    if n <= 8 then (
        sign := 1;
        for i from 0 to n-2 do (
            a := word#i;
            if a > 0 then for j from i+1 to n-1 do (
                b := word#j;
                if a == b then return (0,sort word);
                if a > b then sign = -sign));
        return (sign,sort word));
    if isSorted word then (
        repeated := any(n-1,i -> word#i > 0 and word#i == word#(i+1));
        return (if repeated then 0 else 1,word));
    ordered := sort word;
    if last ordered < 0 then return (1,ordered);
    positiveCount := 0;
    crossings := 0;
    positives := for a in word list (
        if a < 0 then (crossings = crossings + positiveCount; continue);
        positiveCount = positiveCount+1;
        a);
    positiveSign := alternatingSign(positives,take(ordered,-positiveCount));
    (if odd crossings then -positiveSign else positiveSign,ordered))


-- Cache the image of an integral multiple in the coefficient ring.
-- An integer multiple of a nonzero entry can vanish, even in characteristic zero.
nonzeroMultiple = (entry,k) -> (
    multiples := entry#1;
    if multiples#?k then return multiples#k;
    c := k * entry#0;
    multiples#k = if c == 0 then null else (entry#2)(c)
    )

-- Differentiate a column in the divided exterior algebra. Store its integer
-- factors separately from the differential entries in R. A column word and
-- its parity can be reused across tableaux in the same construction.
makeSubstitutions = (D,orderColumn,width,encode) -> (
    differentials := hashTable for x in keys D list x => (
        for p in D#x list (
            if p#1 == 0 then continue;
            (p#0,(p#1,new MutableHashTable from {1 => encode(p#1)},encode))));
    cache := new MutableHashTable;
    columnImage := word -> (
        if width > 1 and cache#?word then return cache#word;
        terms := new MutableList;
        changed := new MutableList from word;
        multiplicities := null;
        sign := 1;
        previous := 0;
        for r from 0 to #word-1 do (
            x := word#r;
            if differentials#?x and (x > 0 or x != previous) then (
                for p in differentials#x do (
                    (y,entry) := p;
                    factor := if y > 0 then 1 else (
                        if multiplicities === null then multiplicities = tally word;
                        multiplicities_y + 1);
                    changed#r = y;
                    (columnSign,ordered) := orderColumn toList changed;
                    if columnSign != 0 and (factor == 1 or nonzeroMultiple(entry,factor) =!= null) then
                        terms#(#terms) = (ordered,sign * columnSign * factor,entry));
                changed#r = x);
            if x < 0 then sign = -sign;
            previous = x);
        image := (sign,toList terms);
        if width > 1 then cache#word = image;
        image
        );
    (T,visit) -> (
        changed := new MutableList from T;
        sign := 1;
        for j from 0 to #T-1 do (
            (columnParity,terms) := columnImage(T#j);
            for p in terms do (
                changed#j = p#0;
                visit(toList changed,j,sign * p#1,p#2));
            changed#j = T#j;
            sign = sign * columnParity))
    )

-- A split into adjacent column factors respects every straightening relation
-- within either factor. Differentiate and straighten the two smaller tableaux,
-- then straighten across their common boundary.
factorSubstitutions = (lambda,substitutions,pairRelation) -> (
    heights := toList conjugate lambda;
    cut := #heights//2;
    makeFactor := lengths -> (
        shape := conjugate new Partition from lengths;
        normal := if #lengths == 2 then (U,j) -> (
            relation := pairRelation(U#0,U#1);
            if relation === null then {(U,1)} else
                apply(relation,p -> ({p#0,p#1},p#2)))
            else (columnReducerWithRelations(shape,pairRelation))(null);
        cache := new MutableHashTable;
        words -> (
            if cache#?words then return cache#words;
            totals := new MutableHashTable;
            -- The change in content determines the input differential entry
            -- for each target of this factor, just as it does for the full tableau.
            owners := new MutableHashTable;
            substitutions(words,(U,j,k,entry) -> (
                for term in normal(U,j) do (
                    V := term#0;
                    a := k*term#1;
                    if totals#?V then totals#V = totals#V + a
                    else (totals#V = a; owners#V = entry))));
            terms := for V in keys totals list (
                k := totals#V;
                if k == 0 then continue;
                entry := owners#V;
                if abs k > 1 and nonzeroMultiple(entry,k) === null then continue;
                (V,k,entry));
            sign := if odd sum(words,col -> #select(col,x -> x<0)) then -1 else 1;
            cache#words = (sign,terms)));
    leftImage := makeFactor take(heights,cut);
    rightImage := makeFactor drop(heights,cut);
    (T,visit) -> (
        L := take(T,cut);
        R := drop(T,cut);
        -- Each substitution below has internally standard factors. The first
        -- possible row violation is the pair of columns at positions cut-1 and cut.
        (sign,leftTerms) := leftImage L;
        for p in leftTerms do visit(p#0 | R,cut,p#1,p#2);
        for p in (rightImage R)#1 do visit(L | p#0,cut,sign * p#1,p#2))
    )

-- Accumulate in the input ring for inexact arithmetic and custom callbacks.
ringDifferentialColumn = (T,substitutions,straighten) -> (
    result := new MutableHashTable;
    substitutions(T,(U,j,k,entry) -> (
        factor := nonzeroMultiple(entry,k);
        for term in straighten(U,j) do (
            (r,m) := term;
            c := factor*m;
            result#r = if result#?r then result#r + c else c)));
    new HashTable from result
    )

-- Straightening preserves the number of each letter. For a given source
-- and target tableau their contents therefore identify the replaced x and y
-- uniquely: y gains one occurrence and x loses one. All paths to this row
-- multiply the same input entry d[y,x]. Sum their integer coefficients
-- before evaluating in R. Only positions used by this column need clearing.
sparseDifferential = (targetModule,sourceModule,columns,substitutions,reduceTableau) -> (
    nrows := numgens targetModule;
    rowIndices := new MutableList;
    columnIndices := new MutableList;
    coefficients := new MutableList;
    values := new MutableList from toList(nrows:0);
    entries := new MutableList from toList(nrows:null);
    for b from 0 to #columns-1 do (
        touched := new MutableList;
        substitutions(columns#b,(U,j,k,entry) -> (
            for term in reduceTableau(U,j) do (
                (r,c) := term;
                if entries#r === null then (
                    entries#r = entry;
                    touched#(#touched) = r);
                values#r = values#r + k*c)));
        for r in touched do (
            k := values#r;
            entry := entries#r;
            entries#r = null;
            values#r = 0;
            if k == 0 then continue;
            c := nonzeroMultiple(entry,k);
            if c === null then continue;
            i := #coefficients;
            rowIndices#i = r;
            columnIndices#i = b;
            coefficients#i = c));
    -- As in map(Module,Module,List), send sparse coordinates and raw entries
    -- to the engine. Both modules are free and the differential has degree zero.
    deg := toSequence toList((degreeLength ring targetModule):0);
    m := rawSparseMatrix2(raw cover targetModule,raw cover sourceModule,deg,
        toList rowIndices,toList columnIndices,toSequence coefficients,0);
    map(targetModule,sourceModule,m)
    )

-- The public tableau format uses one-based (column,row) keys. Internally,
-- immutable column words can be shared by all tableaux in a relation.
tableauColumns = (T,heights) -> apply(#heights,c ->
    for r from 1 to heights#c list T#(c+1,r))

columnsTableau = columns -> hashTable flatten for c from 0 to #columns-1 list
    for r from 0 to #(columns#c)-1 list (c+1,r+1) => columns#c#r

-- One Garnir relation involves only two adjacent, sorted columns. Here row
-- is the zero-based cut on the left, and stop is the movable prefix length
-- on the right. Return triples (new left, new right, integer coefficient).
columnShuffle = (A,B,row,stop) -> (
    if #A == 1 then return (
        if A === B then {}
        else {(B,A,if A#0 < 0 and B#0 < 0 then -1 else 1)});
    fixedLeft := take(A,row);
    left := drop(A,row);
    right := take(B,stop);
    fixedRight := drop(B,stop);
    counts := tally(left | right);
    leftCounts := tally fixedLeft;
    rightCounts := tally fixedRight;

    -- Each multiset split occurs once. A repeated movable letter is odd.
    -- Multiplying with the fixed entries contributes the column signs and,
    -- for divided powers, the binomial coefficient on each side.
    groups := for v in sort keys counts list (
        n := counts#v;
        leftSign := (colsign append(fixedLeft,v))#0;
        rightSign := (colsign prepend(v,fixedRight))#0;
        factors := for a from 0 to n list (
            b := n-a;
            c := leftSign^a * rightSign^b;
            if v < 0 then c * binomial(leftCounts_v+a,a) * binomial(rightCounts_v+b,b) else c);
        (v,n,factors));

    result := new MutableList;
    split := (j,L,R,coefficient) -> (
        if j == #groups then (
            newLeft := sort(fixedLeft | L);
            if newLeft =!= A then
                result#(#result) = (newLeft,sort(R | fixedRight),coefficient)
        ) else (
            (v,n,factors) := groups#j;
            for a from max(0,n-(#right-#R)) to min(n,#left-#L) do (
                c := coefficient * factors#a;
                if c != 0 then (
                    -- Left copies cross earlier, smaller right letters.
                    if v > 0 and odd a and odd(#R) then c = -c;
                    split(j+1,L | toList(a:v),R | toList((n-a):v),c)
                    )
                )
            )
        );
    split(0,{},{},-(colsign(left | right))#0);
    toList result
    )

-- Debug interface for one prescribed shuffle, including its zero self term.
shuffle' = (T,vio,downCol2,heights) -> (
    (col,row) := vio;
    columns := new MutableList from tableauColumns(T,heights);
    result := new MutableHashTable from {T => 0};
    for term in columnShuffle(columns#(col-1),columns#col,row-1,row+downCol2) do (
        columns#(col-1) = term#0;
        columns#col = term#1;
        result#(columnsTableau columns) = term#2);
    new HashTable from result
    )


--Inputs T=tableau, col=column number, len=length of col. 
--Output: T1 with the columns of indices col and col+1 put in order together with correct sign.
columnStandardize = (T,col,len) -> (
    colelts := for j from 1 to len list T#(col,j);
    p := colsign(colelts);
    if p#1 === colelts then return (T,p#0);
    T' := new MutableHashTable from T;
    for j from 1 to len do T'#(col,j) = (p_1)#(j-1);
    (new HashTable from T',p_0)
    )




--Inputs T=tableau, i=integer. 
--Output: The length of row i of T.
lengthrow = (T,i) -> (
    answer :=0;
    while T#?(answer+1,i) do answer = answer+1;
    answer
    )

--Inputs: T=tableau, j=integer. 
--Output: The length of column j of T.
lengthcolumn = (T,j) -> (
    answer :=0;
    while T#?(j,answer+1) do answer = answer+1;
    answer
    )


    
-- In a single symmetric row the odd letters alternate; all other swaps
-- have positive sign. Count the sign of the odd permutation by its cycles.
rowNormalForm = word -> (
    ordered := sort word;
    odds := select(word,a -> a < 0);
    (alternatingSign(odds,take(ordered,#odds)),ordered))

straightenRow = (T,width) -> (
    word := for j from 1 to width list T#(j,1);
    (sign,ordered) := rowNormalForm word;
    if sign == 0 then return hashTable {};
    if ordered === word then hashTable {T => 1}
    else hashTable {(hashTable for j from 1 to width list (j,1) => ordered#(j-1)) => sign}
    )

-- Apply a local two-column relation inside a tableau, collecting its
-- coefficients over ZZ. A known target basis supplies the standard leaves.
columnReduction = (pairRelation,cache,targetIndexed) -> (
    reduceColumns := null;
    reduceColumns = (columns,changedColumn) -> (
        if cache#?columns then return cache#columns;
        for c from max(0,changedColumn-1) to #columns-2 do (
            relation := pairRelation(columns#c,columns#(c+1));
            if relation =!= null then (
                if #relation == 0 then return cache#columns = {};
                changed := new MutableList from columns;
                -- Replacing columns c and c+1 leaves pairs before c-1 standard.
                if #relation == 1 then (
                    term := relation#0;
                    changed#c = term#0;
                    changed#(c+1) = term#1;
                    child := reduceColumns(toList changed,c);
                    scale := term#2;
                    return cache#columns = if scale == 1 then child
                        else apply(child,p -> (p#0,scale*p#1)));
                result := new MutableHashTable;
                for term in relation do (
                    changed#c = term#0;
                    changed#(c+1) = term#1;
                    scale := term#2;
                    for p in reduceColumns(toList changed,c) do (
                        key := p#0;
                        coeff := scale*p#1;
                        result#key = if result#?key then result#key + coeff else coeff));
                return cache#columns = select(pairs result,p -> p#1 != 0)));
        if targetIndexed then error "standard tableau missing from differential target";
        {(columns,1)});
    reduceColumns
    )

-- Find a single Garnir relation on two sorted columns. The absence of a
-- violation is distinct from a relation whose straightened value is zero.
columnRelation = (A,B) -> (
    for r from 0 to #B-1 do (
        a := A#r;
        b := B#r;
        if a > b or (a == b and b < 0) then (
            stop := r+1;
            while stop < #B and B#stop == b do stop = stop+1;
            return columnShuffle(A,B,r,stop)));
    null)

-- Normalize adjacent pairs once per construction. A null relation marks a
-- standard pair; an empty expansion means that the pair straightens to zero.
makePairRelation = () -> (
    cache := new MutableHashTable;
    normalize := columnReduction(columnRelation,new MutableHashTable,false);
    (A,B) -> (
        key := (A,B);
        if cache#?key then return cache#key;
        if #A == 1 then return cache#key = columnRelation(A,B);
        pair := {A,B};
        expansion := normalize(pair,0);
        cache#key = if #expansion == 1 and expansion#0#0 === pair then null
            else apply(expansion,p -> (p#0#0,p#0#1,p#1)))
    )

makeColumnReducer = lambda -> columnReducerWithRelations(lambda,
    if lambda#0 > 2 then makePairRelation() else columnRelation)

columnReducerWithRelations = (lambda,pairRelation) -> (
    rows -> (
        -- With a target basis, each standard leaf already has its basis
        -- coordinate. These complete reductions are local to this degree.
        cache := new MutableHashTable;
        if rows =!= null then scan(#rows,i -> cache#(rows#i) = {(i,1)});
        if #lambda == 1 then return (columns,changedColumn) -> (
            if cache#?columns then return cache#columns;
            word := apply(columns,first);
            (sign,ordered) := rowNormalForm word;
            if sign == 0 then return {};
            sorted := if ordered === word then columns else apply(ordered,v -> {v});
            key := if rows === null then sorted else cache#sorted#0#0;
            {(key,sign)});
        if lambda#0 == 1 then return (columns,changedColumn) ->
            if rows === null then {(columns,1)} else cache#columns;
        columnReduction(pairRelation,cache,rows =!= null))
    )

-- Adapt the public tableau format to the same integral reduction as the
-- differential. All columns are normalized for a public straightening call.
makeStraightener = lambda -> (
    if #lambda == 1 then return (T,col) -> straightenRow(T,lambda#0);
    heights := conjugate lambda;
    if #heights == 1 then return (T,col) -> (
        (U,c) := columnStandardize(T,1,heights#0);
        if c == 0 then hashTable {} else hashTable {U => c});
    reduceColumns := (makeColumnReducer lambda)(null);
    (T,col) -> (
        columns := new MutableList from tableauColumns(T,heights);
        coefficient := 1;
        for j from (if col === null then 0 else col-1)
              to (if col === null then #heights-1 else col-1) do (
            (c,word) := colsign columns#j;
            if c == 0 then return hashTable {};
            coefficient = coefficient*c;
            columns#j = word);
        terms := reduceColumns(toList columns,0);
        hashTable for p in terms list (columnsTableau(p#0)) => coefficient * p#1)
    )

-- Express a tableau as an integral combination of standard tableaux.
straightenTableau = (T,Lambda) -> (
    lambda := tableauShape Lambda;
    if #lambda == 0 then (
        if #T != 0 then error "expected an empty tableau for the empty partition";
        return hashTable {(hashTable {}) => 1});
    if class T === MutableHashTable then T = new HashTable from T;
    (makeStraightener lambda)(T,null)
    )

--Inputs: s=integer, H=HashTable.
--Output: a new HashTable obtained from H by multiplying the entries by s         
scalarMultiply = (s,H) -> (
    L := keys H;
    new HashTable from apply(L, i -> (i=>H#i*s))
    )





beginDocumentation()
doc ///
  Key
   SchurComplexes
  Headline
     Schur functors of chain complexes
  Description
   Text
      This package computes the Schur complex $S_{\lambda}F_{\bullet}$ associated to a bounded chain complex $F_{\bullet}$ of finitely-generated free modules,  and a partition $\lambda$. Our conventions are the transpose of the convention in "Cohomology of Vector Bundles and Syzygies", by Jerzy Weyman, Chapter 2.4.

///

doc///
  Key
   straightenTableau
  Headline
   Straightening law for Z/2Z-graded tableau
  Usage
   S=straightenTableau(T,lambda)
  Inputs
   T: HashTable
     with keys $(i,j)$ representing the box of the Young diagram in column $i$ and row $j$. The values of {\tt T} are the entries of the boxes.
   lambda: List
  Outputs
   S: HashTable
     with keys representing standard tableaux and values representing the coefficients.
  Description
   Text
     This function takes a $\mathbb{Z}/2\mathbb{Z}$-graded Young tableau and expresses it as a linear combination of standard tableau. Positive entries in the tableaux correspond to even elements, and negative entries correspond to odd elements.
     
     The user inputs the Young tableau {\tt T} in the form of a hash table, and a partition of the same shape as {\tt T}, in the form of a list. The key $(i,j)$ in the hash table of {\tt T} corresponds to the box of {\tt T} in column $i$ and row $j$. The values are the entries of the boxes of {\tt T}. 
     
     The output is a hash table with keys representing standard tableaux and values representing the coefficients in the linear combination.
     
   Example
    T = new HashTable from {(1,1) => -3, (1,2) => -2, (1,3) => -2, (2,1) => 1, (2,2) => 2, (2,3) => 3, (3,1) => -1, (3,2) => -1};
    lambda = {3,3,2};
    straightenTableau(T,lambda)
    
   Text
     We compute a second example.
     
   Example
    T = new HashTable from {(1,1) => -1, (1,2) => -2, (1,3) => 3, (2,1) => 2, (2,2) => 1, (2,3) => -3};
    lambda = {2,2,2};
    straightenTableau(T,lambda)

   Text
     Trailing zero parts leave the diagram unchanged. For the empty partition, the empty tableau is standard and has coefficient one.

   Example
    T = hashTable {};
    (straightenTableau(T,{}))#T
    
  SeeAlso
    schurComplex
    
///

doc ///  
  Key
   schurComplex
  Headline
   Schur functors of chain complexes
  Usage
   G=schurComplex(lambda,F)
  Inputs
   lambda: List
   F: Complex
  Outputs
   G: Complex
  Description
   Text
     This function computes the Schur complex associated to a partition $\lambda$ and a bounded complex $F_{\bullet}$ of finitely-generated free modules over a commutative ring.
   
     The user inputs the partition $\lambda$ as a list and the chain complex $F_{\bullet}$. The partition may include trailing zero parts.
   
     In the following example, {\tt F} is the Koszul resolution of $R/(x,y,z)$ over $R=\mathbb{Z}[x,y,z]$. The partition $(1,1)$ gives the second exterior power of {\tt F}.
     
   Example
    R=ZZ[x,y,z];
    I=ideal(x,y,z);
    F=freeResolution I;
    lambda={1,1};
    G=schurComplex(lambda,F)
    G.dd
    
   Text
     As a second example, we consider the ring of polynomial functions $R=\mathbb{Q}[x_{i,j}]$ on the space of 2 x 4 generic matrices. We set the complex {\tt F} to be the map $R^4\to R^2$ given by the generic matrix $(x_{i,j})$. We compute the third symmetric power {\tt G} of {\tt F}, in which case {\tt lambda} is the partition $(3)$. By Weyman "Cohomology of Vector Bundles and Syzygies", Exercise 6.34(d), the Schur complex {\tt G} is exact except in degree zero. We verify this by computing the Hilbert series of each homology module of {\tt G}.
     
   Example
    R=QQ[x11,x21,x12,x22,x13,x23,x14,x24];
    M=genericMatrix(R,x11,2,4);
    F = complex {M};
      -- F = new ChainComplex; F.ring = R; F#0=target M; F#1=source M; F.dd#1=M;
    lambda={3};
    G=schurComplex(lambda,F)
    G.dd
    apply(1+length G,i->reduceHilbert hilbertSeries HH_i(G))
    
   Text
     We compute a third example. 
     
   Example
    R=ZZ/7[x,y,z,w];
    I=ideal(x*z-y^2,x*w-y*z, y*w-z^2);
    F=freeResolution I;
    lambda={2,1};
    G=schurComplex(lambda,F)
    G.dd

   Text
    If the input complex F has a (multi)grading, the resulting Schur complex does as well. Here we use the bigraded Cox ring of the third Hirzebruch surface.
    
   Example
    R = QQ[x_0..x_3, Degrees => {{1,0},{-3,1},{1,0},{0,1}}, Heft => {1,4}];
    F = koszulComplex {x_0^4*x_1 - x_2*x_3, x_0^2};
    lambda = {2,2};
    G = schurComplex(lambda, F);
    G.dd
    assert isHomogeneous G

   Text
    A column uses divided powers on generators of odd homological degree. For an odd line with basis $e$ over a field of characteristic two, its exterior square has basis $e^{(2)}$. The unnormalized antisymmetrizer in Definition 2.1 of the companion paper, "Computing Schur complexes", sends $e\otimes e$ to $2(e\otimes e)=0$. The divided-power embedding used here sends $e^{(2)}$ to $e\otimes e$.

   Example
    k = ZZ/2;
    F = complex(k^1, Base => -1);
    G = schurComplex({1,1},F);
    (min G, max G, rank G_(-2))

   Text
    For the empty partition the output is the base ring in homological and internal degree zero, including when the input is the zero complex.

   Example
    G = schurComplex({},complex(QQ^0));
    (min G, max G, rank G_0)

  SeeAlso
    straightenTableau
///

TEST ///
    R=QQ[x11,x21,x12,x22,x13,x23,x14,x24]
    M=genericMatrix(R,x11,2,4)
    F = complex {M};
    --F = new ChainComplex; F.ring = R; F#0=target M; F#1=source M; F.dd#1=M;
    lambda={3}
    G=schurComplex(lambda,F)
    assert(isHomogeneous G)
    H=reduceHilbert hilbertSeries HH_1(G)
    H1=lift(numerator(H),ZZ)
    assert (H1 === 0)
///


TEST ///-------this Schur complex is exact by Proposition 2.4.7(a) Weyman "Cohomology of Vector Bundles and Syzygies"
    R=ZZ[x,y,z]
    M=id_(R^3)
    F = complex({M}, Base => -7);
    --F= new ChainComplex; F.ring = R; F#-7=target M; F#-6=source M; F.dd#-6=M;
    lambda={3,1}
    G=schurComplex(lambda,F)
    assert isHomogeneous G
    H={}
    for i from -28 to -24 do H=H|{reduceHilbert hilbertSeries HH_i(G)}
    H1=unique H
    H2=lift(numerator(H1_0),ZZ)
    assert (#H1 === 1 and H2 === 0)
///



TEST ///
    R=ZZ[x,y];
    F=freeResolution ideal (x,y);
    lambda={1,1};
    S=schurComplex(lambda,F);
    assert(isHomogeneous S);
    N2=S.dd_2;
    M2=matrix{{y,x,0,x},{0,y,x,-y}};
    assert((N2-M2==0))
///

TEST ///
    S = QQ[x_0..x_3, Degrees => {{1,0},{-3,1},{1,0},{0,1}}, Heft => {1,4}];
    I= ideal vars S;
    F= res I;
    Lambda={1,1};
    G=schurComplex(Lambda,F);
    assert(isHomogeneous G)
///    


TEST ///
    T = new HashTable from {(1,1) => 2, (1,2) => 1};
    lambda = {1,1};
    S=straightenTableau(T,lambda);
    T2=new HashTable from{(1,1)=> 1, (1,2)=>2};
    output=new HashTable from{T2=> -1};
    assert (S===output)
///

TEST ///
    T = new HashTable from {(1,1) => -3, (1,2) => -2, (1,3) => -2, (2,1) => 1, (2,2) => 2, (2,3) => 3, (3,1) => -1, (3,2) => -1};
    lambda = new Partition from {3,3,2};
    S=straightenTableau(T,lambda);
    T1= new HashTable from {(1,1)=> -3, (1,2)=>-2, (1,3)=> -2, (2,1)=> -1, (2,2)=> -1, (2,3)=> 1, (3,1)=> 2, (3,2)=> 3};
    T2= new HashTable from {(1,1)=> -3, (1,2)=>-2, (1,3)=> -2, (2,1)=> -1, (2,2)=> -1, (2,3)=> 2, (3,1)=> 1, (3,2)=> 3};
    T3= new HashTable from {(1,1)=> -3, (1,2)=>-2, (1,3)=> -2, (2,1)=> -1, (2,2)=> -1, (2,3)=> 3, (3,1)=> 1, (3,2)=> 2};
    Output= new HashTable from {T1=> 1, T2=> -1, T3=> 1};
    assert(S===Output)
///

-- internal tableau utilities: lengthrow/lengthcolumn (row/column lengths), homologicalDegree
-- and tableauInternalDegree (degree sums over a tableau's entries), and scalarMultiply
TEST ///
debug SchurComplexes
T = new HashTable from {(1,1)=>1,(2,1)=>1,(3,1)=>1,(1,2)=>1,(2,2)=>1}
assert(lengthrow(T,1) == 3)
assert(lengthrow(T,2) == 2)
assert(lengthcolumn(T,1) == 2)
assert(lengthcolumn(T,3) == 1)
T2 = new HashTable from {(1,1)=>1,(1,2)=>-1,(2,1)=>2}
assert(homologicalDegree(T2,{(0,1),(4,1)},{(3,1)}) == 7)
assert(tableauInternalDegree(T2,{10,20},{30}) == 60)
assert(scalarMultiply(3, new HashTable from {1=>2,2=>5}) === new HashTable from {1=>6,2=>15})
///

-- sgn: the Z/2-graded sign of a permutation -- ordinary inversion sign, except a
-- transposition of two odd (negative) entries contributes +1, not -1
TEST ///
debug SchurComplexes
assert(sgn({1,2},{0,1}) == 1)
assert(sgn({1,2},{1,0}) == -1)
assert(sgn({-1,-2},{1,0}) == 1)
assert(sgn({1,2,3},{2,1,0}) == -1)
///

-- columnStandardize sorts a tableau column with the Z/2 sign rule: an even-even swap
-- flips the sign, a repeated positive entry forces sign 0, odd entries never flip the sign
TEST ///
debug SchurComplexes
csA = columnStandardize(new HashTable from {(1,1)=>2,(1,2)=>1},1,2)
assert(csA_1 == -1)
assert((csA_0)#(1,1) == 1 and (csA_0)#(1,2) == 2)
assert((columnStandardize(new HashTable from {(1,1)=>1,(1,2)=>1},1,2))_1 == 0)
csC = columnStandardize(new HashTable from {(1,1)=>-1,(1,2)=>-2},1,2)
assert(csC_1 == 1)
assert((csC_0)#(1,1) == -2 and (csC_0)#(1,2) == -1)
///

-- standardZ2Tableaux generates the standard Z/2-graded tableaux indexing the Schur-complex
-- basis: a single box gives m+n of them; in general their count equals the total rank of
-- schurComplex, and each one is a fixed point of straightenTableau.
TEST ///
debug SchurComplexes
assert(#standardZ2Tableaux(new Partition from {1},2,3) == 5)
assert(#standardZ2Tableaux(new Partition from {1},3,4) == 7)
R = QQ[x11,x21,x12,x22,x13,x23,x14,x24]
F = complex {genericMatrix(R,x11,2,4)}
G = schurComplex({3}, F)
assert(#standardZ2Tableaux(new Partition from {3}, rank F_1, rank F_0) == sum for i from min G to max G list rank G_i)
tabs = standardZ2Tableaux(new Partition from {2,1}, 2, 2)
assert(#tabs == 20)
assert(all(tabs, T -> straightenTableau(T, {2,1}) === new HashTable from {T => 1}))
///

-- tableauxDiff builds the Schur-complex differential; isWellDefined confirms d^2 = 0,
-- a stronger check than the isHomogeneous assertions in the existing tests
TEST ///
R = ZZ[x,y]
assert isWellDefined schurComplex({1,1}, freeResolution ideal(x,y))
R = ZZ/7[x,y,z,w]
assert isWellDefined schurComplex({2,1}, freeResolution ideal(x*z-y^2,x*w-y*z,y*w-z^2))
///

-- straightenTableau / recursiveStraighten is a projection onto the standard-tableau basis:
-- a column with a repeated positive (even) entry straightens to zero, and the partition
-- argument may be given as a List or a Partition with identical results
TEST ///
debug SchurComplexes
assert(straightenTableau(new HashTable from {(1,1)=>1,(1,2)=>1}, {1,1}) === new HashTable from {})
Tns = new HashTable from {(1,1)=>2,(2,1)=>1}
s = straightenTableau(Tns,{2})
assert(s === new HashTable from {new HashTable from {(1,1)=>1,(2,1)=>2} => 1})
assert(s === straightenTableau(Tns, new Partition from {2}))
///

-- permutedTableau rewrites two adjacent tableau columns from a value list L via a pair of
-- index subsets; entries of column col1 above the cutoff row1 are left untouched
TEST ///
debug SchurComplexes
T = new HashTable from {(1,1)=>10,(1,2)=>11,(2,1)=>20,(2,2)=>21}
assert(permutedTableau(T, ({0,2},{1,3}), 1, 2, 1, 2, {100,200,300,400}) === new HashTable from {(1,1)=>100,(1,2)=>300,(2,1)=>200,(2,2)=>400})
assert(permutedTableau(T, ({0},{1,2}), 2, 2, 1, 2, {100,200,300,400}) === new HashTable from {(1,1)=>10,(1,2)=>100,(2,1)=>200,(2,2)=>300})
///

-- shuffle' performs one step of the straightening law at a column violation, returning the
-- shuffling relation as a linear combination.  The exact output is pinned for a small case,
-- and straightening the combination is checked to recover straightening the input tableau.
TEST ///
debug SchurComplexes
straightenCombo = (H, lam) -> (
    res := new MutableHashTable from {};
    for k in keys H do (
        s := straightenTableau(k, lam);
        for sk in keys s do (
            c := (H#k)*(s#sk);
            if res#?sk then res#sk = res#sk + c else res#sk = c));
    new HashTable from select(pairs res, p -> p#1 != 0));
Ta = new HashTable from {(1,1)=>2,(2,1)=>1}
sa = shuffle'(Ta, (1,1), 0, new Partition from {1,1})
assert(sa === new HashTable from {Ta => 0, new HashTable from {(1,1)=>1,(2,1)=>2} => 1})
assert(straightenCombo(sa, {2}) === straightenTableau(Ta, {2}))
Tb = new HashTable from {(1,1)=>2,(1,2)=>4,(2,1)=>1,(2,2)=>3}
sb = shuffle'(Tb, (1,1), 0, new Partition from {2,2})
assert(straightenCombo(sb, {2,2}) === straightenTableau(Tb, {2,2}))
///

-- A zero term below the support cannot change the one-box Schur functor.
TEST ///
A = complex(QQ^1, Base => 1)
B = complex {QQ^0, QQ^1}
assert(A == B)
assert(schurComplex({1},A) == A and schurComplex({1},B) == A)
R = QQ[x,y, Degrees => {{1,0},{0,1}}]
f = matrix{{x*y^2}}
for b in {-3,-2,1,2} do (
    F := complex({f}, Base => b);
    G := schurComplex({1},F);
    assert(min G == b and max G == b+1);
    assert(degrees G_b == degrees F_b and degrees G_(b+1) == degrees F_(b+1));
    assert(isWellDefined G and isHomogeneous G);
    assert(G.dd_(b+1) == f or G.dd_(b+1) == -f))
///

-- The exterior square has degrees 1,2,3,4,6 and zero differential in each degree.
TEST ///
for R in {QQ, ZZ/3, QQ[x,y, Degrees => {{1,0},{0,1}}]} do (
    F := complex {R^1,R^1,R^0,R^1};
    G := schurComplex({1,1},F);
    assert(ring G === R and isWellDefined G and isHomogeneous G);
    assert(min G == 1 and max G == 6);
    assert(apply(7,i -> rank G_i) == {0,1,1,1,1,0,1});
    assert(all(2..6,i -> G.dd_i == 0)))
///

-- Weight zero is the tensor unit, with the empty tableau as its unique basis element.
TEST ///
R = QQ[x,y, Degrees => {{1,0},{0,1}}]
t = new HashTable from {}
for lambda in {{}, first partitions 0, {0}, new Partition from {0,0}} do (
    assert(straightenTableau(t,lambda) === new HashTable from {t => 1});
    for F in {complex(R^0, Base => 5), complex({matrix{{x,y}}}, Base => -2)} do (
        G := schurComplex(lambda,F);
        assert(ring G === R and min G == 0 and max G == 0);
        assert(G == complex(R^1) and degrees G_0 == {{0,0}})))
singleton = new HashTable from {(1,1) => 1}
assert((try straightenTableau(singleton,{}) else null) === null)
F = complex(R^1, Base => 2)
assert(schurComplex({1,0},F) == F)
assert(straightenTableau(singleton,{1,0}) === new HashTable from {singleton => 1})
///

-- Repeated odd entries in a column represent a divided square in characteristic two.
TEST ///
K = ZZ/2
F = complex(K^1, Base => -1)
G = schurComplex({1,1},F)
assert(G == complex(K^1, Base => -2))
///

-- An integer multiple of a polynomial differential entry can vanish in a
-- characteristic-zero ring. The row square sums contributions from separate
-- columns; the exterior square also has a divided-power coefficient.
TEST ///
A = ZZ[u,v]
R = A/ideal(2*u)
a = R_0
b = R_1
assert(char R == 0 and a != 0 and 2*a == 0 and 2*b != 0)
F = complex({matrix {{a,b}}}, Base => 1)
S = schurComplex({2},F)
assert(isHomogeneous S and isWellDefined S)
assert(entries S.dd_4 == {{0_R,-b,0_R},{0_R,a,-2*b}})
E = schurComplex({1,1},F)
assert(isHomogeneous E and isWellDefined E)
assert(entries E.dd_3 == {{0_R,-2*b}} and entries E.dd_4 == {{-b},{a}})
///


-- At finite precision, repeated addition can round differently from scaling once.
TEST ///
K = RR_53
a = promote(1/10,K)
F = complex({matrix {{a}}}, Base => 1)
S = schurComplex({10},F)
assert(toExternalString(S.dd_20_(0,0)) === toExternalString(sum toList(10:-a)))
///

-- Compare the factor differential with letter-by-letter differentiation.
TEST ///
debug SchurComplexes
-- The two directions and the left-factor parity both occur in this Koszul input.
for k in {QQ,ZZ/2} do (
    R := k[x,y];
    D := hashTable {-2 => {(1,y)}, -1 => {(1,x)}, 2 => {(-1,-y),(-2,x)}};
    tidy := image -> hashTable select(pairs image,p -> p#1 != 0);
    for parts in {{3,2,1},{5,2,1}} do (
        shape := new Partition from parts;
        pairsNormal := makePairRelation();
        normalize := (columnReducerWithRelations(shape,pairsNormal))(null);
        scanOne := makeSubstitutions(D,colsign,shape#0,c -> c);
        scanFactors := factorSubstitutions(shape,scanOne,pairsNormal);
        scan(standardColumnTableaux(shape,2,2), T -> (
            a := tidy ringDifferentialColumn(T,scanOne,normalize);
            b := tidy ringDifferentialColumn(T,scanFactors,normalize);
            assert(a === b)))))
///

end;



restart
uninstallPackage "SchurComplexes"
installPackage "SchurComplexes"



