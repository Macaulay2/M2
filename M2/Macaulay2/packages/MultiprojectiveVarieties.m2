
-*
   Copyright 2020-2027, Giovanni Staglianò.

   You may redistribute this file under the terms of the GNU General Public
   License as published by the Free Software Foundation, either version 2 of
   the License, or any later version.
*-

if version#"VERSION" < "1.26.06" then error "this package requires Macaulay2 version 1.26.06 or newer";

newPackage(
    "MultiprojectiveVarieties",
    Version => "2.7.3",
    Date => "January 1, 2027",
    Authors => {{Name => "Giovanni Staglianò", Email => "giovanni.stagliano@unict.it"}},
    Headline => "multi-projective varieties and multi-rational maps",
    Keywords => {"Projective Algebraic Geometry"},
    PackageImports => {"PrimaryDecomposition","TangentCone"},
    PackageExports => {"Cremona","SparseResultants","Varieties"},
    DebuggingMode => false,
    Reload => false,
    Certification => {
	 "journal name" => "The Journal of Software for Algebra and Geometry",
	 "journal URI" => "https://msp.org/jsag/",
	 "article title" => "Computations with rational maps between multi-projective varieties",
	 "acceptance date" => "31 August 2021",
	 "published article URI" => "https://msp.org/jsag/2021/11-1/p14.xhtml",
	 "published article DOI" => "10.2140/jsag.2021.11.143",
	 "published code URI" => "https://msp.org/jsag/2021/11-1/jsag-v11-n1-x14-MultiprojectiveVarieties.m2",
	 "release at publication" => "5831dc6b020fae7365f257256b92539d5d496954",	    -- git commit number in hex
	 "version at publication" => "2.3",
	 "volume number" => "11",
	 "volume URI" => "https://msp.org/jsag/2021/11-1/"
	 }
)

if Cremona.Options.Version < "5.3.0" then error "the package Cremona is outdated (required version 5.3.0 or newer); see updatePackage";

export{"MultiprojectiveVariety", "projectiveVariety", "Saturate", "projections", "projectionMaps", "fiberProduct",
       "EmbeddedProjectiveVariety", "linearlyNormalEmbedding", "linearSpan", "tangentSpace", "coneOfLines", "sectionalGenus", "sumUp",
       "RationalMap", "rationalMap", "baseLocus", "degreeSequence", "inverse2",
       "toLegacyRationalMap",
       "∏","⋂","⋃","PP",
       "ambientVariety",
       "GrassmannianVariety", "GG", "schubertCycle", "cycleClass",
       "segreEmbedding",
       "QuadricFibration", "quadricFibration",
       "WeightedProjectiveVariety","WeightedRationalMap",
       "RAT"}

debug Cremona;
debug SparseResultants;

importFrom("Resultants",{"fanoVariety","varietySweptOutByLinearSpaces"});

MultiprojectiveVariety = new Type of MutableHashTable;

globalAssignment MultiprojectiveVariety;

MultiprojectiveVariety.synonym = "multi-projective variety";

EmbeddedProjectiveVariety = new Type of MultiprojectiveVariety;

globalAssignment EmbeddedProjectiveVariety;

EmbeddedProjectiveVariety.synonym = "embedded projective variety";

WeightedProjectiveVariety = new Type of MultiprojectiveVariety; -- this isn't really a subtype

globalAssignment WeightedProjectiveVariety;

WeightedProjectiveVariety.synonym = "weighted projective variety";

projectiveVariety = method(TypicalValue => MultiprojectiveVariety, Options => {MinimalGenerators => true, Saturate => true});

projectiveVariety Ideal := o -> I -> (
    if I.cache#?GrassmannianVariety then return I.cache#GrassmannianVariety;
    if I.cache#?"multiprojectiveVariety" then return I.cache#"multiprojectiveVariety";
    R := ring I;
    if not isPolynomialRing R then error "expected an ideal in a polynomial ring";
    if not isField coefficientRing R then error "the coefficient ring needs to be a field";
    m := multigens R;
    if flatten m != gens R then error "the given grading on the polynomial ring is not allowed: the degree of each variable must be a standard basis vector of ZZ^r in the commonly used order";
    if not isHomogeneous I then error ("attempting to construct projective variety from a non-homogeneous ideal: numgens ring: "|(toString numgens R)|", degrees: "|(toString toSequence degrees R));
    isAmbient := gens I == 0;
    if isAmbient then (
        if R#?GrassmannianVariety then return (I.cache#GrassmannianVariety = R#GrassmannianVariety);
        if R#?"multiprojectiveVariety" then return (I.cache#"multiprojectiveVariety" = R#"multiprojectiveVariety");
    );
    J := I;
    if o.Saturate then (
        if not(J.cache#?"isMultisaturated" and J.cache#"isMultisaturated") then (
            for x in m do J = saturate(J,ideal x,MinimalGenerators=>o.MinimalGenerators);
            J.cache#"isMultisaturated" = true;
        );
    ) else if o.MinimalGenerators then J = trim J;
    if J === I then J = I;
    if o.Saturate and (not I.cache#?"isMultisaturated") then I.cache#"isMultisaturated" = if I === J then true else I == J;
    X := new MultiprojectiveVariety from {
        symbol cache => new CacheTable,
        "idealVariety" => J,
        "ringVariety" => null,
        "dimVariety" => if any(flatten entries gens J,isUnit) then -1 else null,
        "dimAmbientSpaces" => apply(m, n -> (#n)-1),
        "multigens" => m,
        "multidegree" => null,
        "projections" => null
    };
    if degreeLength R == 1 then (if max flatten degrees R >= 2 then X = new WeightedProjectiveVariety from X else X = new EmbeddedProjectiveVariety from X);
    if isAmbient then (X#"ringVariety" = R; R#"multiprojectiveVariety" = X);
    J.cache#"multiprojectiveVariety" = X;
    I.cache#"multiprojectiveVariety" = J.cache#"multiprojectiveVariety"
);

projectiveVariety Ring := o -> R -> (
    if R#?GrassmannianVariety then return R#GrassmannianVariety;
    if R#?"multiprojectiveVariety" then return R#"multiprojectiveVariety";
    I := ideal R;
    if not isPolynomialRing ambient R then error "expected the ambient ring to be polynomial";
    if o.Saturate or I.cache#?"isMultisaturated" then if not isMultisaturated I then error "the ideal is not multi-saturated";
    if I.cache#?"multiprojectiveVariety" then (
        X := I.cache#"multiprojectiveVariety";
        if X#"ringVariety" === null then X#"ringVariety" = R;
        if X#"ringVariety" === R then return (R#"multiprojectiveVariety" = X);
    );
    Y := projectiveVariety(I,MinimalGenerators=>false,Saturate=>false);
    if Y#"ringVariety" =!= null and Y#"ringVariety" =!= R then error "internal error encountered: double assignment for ring of projective variety";
    Y#"ringVariety" = R;
    R#"multiprojectiveVariety" = Y
);

isMultisaturated = (cacheValue "isMultisaturated") (I -> I == multisaturate I);

projectiveVariety MultidimensionalMatrix := o -> A -> projectiveVariety(ideal(A!),MinimalGenerators=>true,Saturate=>false);

projectiveVariety (List,Ring) := o -> (l,K) -> (
    if not all(l,i -> instance(i,ZZ)) then error "expected a list of integers";
    if not isField K then error "expected a field";
    if #l == 0 or min l < 0 then return projectiveVariety(K[],MinimalGenerators=>false,Saturate=>false);
    X := projectiveVariety(ring first first gensRing(K,apply(l,i -> i+1)),MinimalGenerators=>false,Saturate=>false);
    X.cache#"euler" = product apply(l,i -> i+1);
    X.cache#"top" = X;
    X.cache#"singularLocus" = 0_X;
    X.cache#"displayExpression" = netTexDescription(X,"UseName"=>false);
    X
);

projectiveVariety (ZZ,Ring) := o -> (l,K) -> projectiveVariety({l},K);

projectiveVariety (List,List,Ring) := o -> (n,d,K) -> (
    if #n != #d then error "expected two lists of the same length";
    if not all(n,i -> instance(i,ZZ) and i >= 0) then error "Segre-Veronese variety: expected a list of nonnegative dimensions";
    if not all(d,i -> instance(i,ZZ) and i > 0) then error "Segre-Veronese variety: expected a list of positive degrees";
    if K#?(n,d,"SegreVeroneseVariety") then return K#(n,d,"SegreVeroneseVariety");
    P := projectiveVariety(n,K);
    f := multirationalMap apply(#d, i -> legacyRationalMap gens image basis(toList(i : 0) | {d_i} | toList(#d - i - 1 : 0),ring P));
    f = multirationalMap(f,image f);
    if f#"isDominant" =!= true then error "internal error encountered";
    f#"isBirational" = true;
    X := image f;
    X.cache#"euler" = product apply(n,i -> i+1);
    X.cache#"top" = X;
    X.cache#"singularLocus" = 0_X;
    X.cache#"rationalParametrization" = (parametrize source f) * f;
    K#(n,d,"SegreVeroneseVariety") = X
);
projectiveVariety (ZZ,ZZ,Ring) := o -> (n,d,K) -> projectiveVariety({n},{d},K);

----------------------------------
higherSecantVarietyToRationalNormalScroll = method(); -- see p. 167 de [Hubert Flenner, Liam O’Carroll, Wolfgang Vogel]
higherSecantVarietyToRationalNormalScroll (Array,ZZ,Ring) := (d,k,K) -> (
    if not (#d > 0 and all(d,i -> instance(i,ZZ))) then error "expected an array of integers";
    d = toList d;
    N := sum d + #d -1;
    if k <= 0 or min d < 0 then return 0_(projectiveVariety(N,K));
    if k+1 > sum(#d,s -> max(d_s-k+1,0)) then return projectiveVariety(N,K);
    t := gensRing(K,apply(d,i -> i+1));
    M := sub(fold((x,y)->x|y,apply(#d,s -> matrix for i to k list for j to d_s-k list t_s_(i+j))),vars ring projectiveVariety(N,K));
    X := projectiveVariety(ideal apply(subsets(numColumns M,k+1),m -> det submatrix(M,m)),MinimalGenerators=>false,Saturate=>false);
    X#(symbol matrix) = M;
    X
);
ringWeightedProjectiveSpace = memoize ((d,K) -> newRing(Grass(0,#d-1,K),Degrees=>toList(d)));
setParametrizationOfWeightedProjectiveSpace = P -> (
    if not(degreeLength ring P == 1 and codim P == 0) then error "expected a weighted-projective space";
    if P.cache#?"rationalParametrization" then return P;
    a := flatten degrees ring P;
    if min a > 1 then return P; -- not implemented yet
    i0 := position(a,i->i == 1);
    K := coefficientRing P;
    n := dim P; x := gens ring P;
    P' := PP_K^n; y := gens ring P';
    f := legacyRationalMap(ring P,ring P',apply(n+1,i -> x_i * (x_i0)^((max a) - a_i)));
    g := legacyRationalMap(ring P',ring P,apply(n+1,i -> y_i * (y_i0)^(a_i-1)));
    f = multirationalMap f; g = multirationalMap g;
    f#"isBirational" = true; g#"isBirational" = true;
    f#"isDominant" = true; g#"isDominant" = true;
    f#"inverse" = g; g#"inverse" = f;
    if g * f != 1 then error "internal error encountered: wrong parametrization of the weighted projective space";
    P.cache#"rationalParametrization" = g;
    P
);
PP = new ScriptedFunctor from {
    symbol ring => null,
    argument => (
        A -> (
            if instance(A,Ring) then (if not isField A then error "expected a field" else (PP.ring = A; <<"-- the ring "<<toString(PP.ring)<<" is set to be the default coefficient ring; now PP may be used as an abbreviation for PP_("<<toString(PP.ring)<<")"<<endl; return PP));
            if PP.ring === null then error "coefficient ring required: you may set a ring K as default coefficient ring using PP(K)";
            return PP_(PP.ring) A;
        )
    ),
    superscript => (
        B -> (
            if PP.ring === null then error "coefficient ring required: you may set a ring K as default coefficient ring using PP(K)";
            return PP_(PP.ring)^B;
        )
    ),
    subscript => (
        K -> (
            if not (instance(K,Ring) and isField K) then error "expected a field";
            if PP.ring === null then PP.ring = K;
            errStr := toString(///These are some ways of using PP:///||///PP^n -> n-dimensional projective space///||///PP^{n1,n2,...} -> product of projective spaces: PP^n1 x PP^n2 x ...///||///PP^(n,d) -> d-uple embedding of PP^n: v_d(PP^n)///||///PP^({n1,n2,...},{d1,d2,...}) -> Segre-Veronese variety: v_d1(PP^n1) x v_d2(PP^n2) x ...///||///PP[a1,a2,...] -> rational normal scroll: P(O(a1))+P(O(a2))+...///||///PP([a1,a2,...],k) -> k-th secant variety of PP[a1,a2,...]///||///(PP([a1,a2,...],k)).matrix -> the matrix from which PP([a1,a2,...],k) is constructed///||///PP(a1,a2,...) -> weighted-projective space///);
            new ScriptedFunctor from {
                superscript => (
                    l -> (
                        if instance(l,List) or instance(l,ZZ) then projectiveVariety(l,K)
                        else if instance(l,Sequence) and #l==2 then projectiveVariety(l_0,l_1,K)
                        else error errStr
                    )
                ),
                argument => (
                    d -> (
                        if instance(d,Array) then higherSecantVarietyToRationalNormalScroll(d,1,K)
                        else if instance(d,Sequence) and #d==2 and instance(d_0,Array) then higherSecantVarietyToRationalNormalScroll(d_0,d_1,K)
                        else if instance(d,Sequence) and all(d,i->instance(i,ZZ) and i>=1) then setParametrizationOfWeightedProjectiveSpace projectiveVariety(ringWeightedProjectiveSpace(d,K),MinimalGenerators=>false,Saturate=>false)
                        else error errStr
                    )
                )
            }
        )
    )
};
----------------------------------

isPoint = (cacheValue "isPoint") (X -> (
    if instance(X,WeightedProjectiveVariety) then (
        if dim X != 0 then return false;
        try parametrize X else return false; -- warning: not implemented yet -- currently this cannot work for subvarieties of PP(a_0,...,a_n) with all a_i>1
        return (codim source parametrize X == 0 and dim source parametrize X == 0 and numgens ring source parametrize X == 1);
    );
    n := X#"dimAmbientSpaces";
    dim X == 0 and sort degrees X == sort pairs tally deepSplice apply(n,entries diagonalMatrix toList(#n:1),(i,d) -> i:d)
));

isGrass = (cacheValue "isGrass") (X -> (
    if instance(X,GrassmannianVariety) then return true;
    try (k,n,K,Vp) := Grass ring X then (
        if isPolynomialRing ring X and k != 0 and k != n-1 then return false;
        X.cache#"top" = X;
        X.cache#"singularLocus" = 0_X;
        X.cache#"GrassInfo" = (k,projectiveVariety(Grass(0,n,K,Vp),Saturate=>false));
        return true;
    ) else return false;
));

expression MultiprojectiveVariety := X -> expression first netTexDescription(X,"Short"=>true); -- retained for backward compatibility with code using expression

net MultiprojectiveVariety := X -> if hasAttribute(X,ReverseDictionary) then toString getAttribute(X,ReverseDictionary) else net(? X);
texMath MultiprojectiveVariety := X -> if hasAttribute(X,ReverseDictionary) then texMath getAttribute(X,ReverseDictionary) else texMath(? X);

ShortTeX = new Type of HashTable;
texMath ShortTeX := x -> x#"tex";
shortTeX = method(TypicalValue => ShortTeX);
shortTeX String := s -> new ShortTeX from {"tex" => s};

shortTeX MultiprojectiveVariety := X -> shortTeX last netTexDescription(X,"UseName"=>false,"Short"=>true);

customWebAppAfterPrint = x -> ( -- replicates Core's private htmlAfterPrint mechanism in WebApp mode
    y := if class x === Sequence then concatenate apply(toList x,html) else html x;
    if class y =!= String then error "invalid html output";
    << endl << (ascii 14) | concatenate(interpreterDepth:"o") | toString lineNumber | (ascii 18) | " : "
    << (ascii 17) | y | (ascii 18) << endl;
);

MultiprojectiveVariety#{WebApp,AfterPrint} = MultiprojectiveVariety#{WebApp,AfterNoPrint} = X -> (
    if isSubvariety X then (
        customWebAppAfterPrint("ProjectiveVariety, ", shortTeX X, " (subvariety of codimension ", dim ambientVariety X - dim X, " in ", shortTeX last netTexDescription(ambientVariety X,"UseName"=>true,"Short"=>true), ")");
    ) else (
        customWebAppAfterPrint("ProjectiveVariety, ", shortTeX X);
    );
);

MultiprojectiveVariety#{Standard,AfterPrint} = MultiprojectiveVariety#{Standard,AfterNoPrint} = X -> (
    << endl << concatenate(interpreterDepth:"o") << lineNumber << " : " << "ProjectiveVariety, " << first netTexDescription(X,"UseName"=>false,"Short"=>true);
    if isSubvariety X then << " (subvariety of codimension " << dim ambientVariety X - dim X << " in " << first netTexDescription(ambientVariety X,"UseName"=>true,"Short"=>true) << ")";
    << endl;
);

toString MultiprojectiveVariety := X -> (
    if codim X == 0 then return "PP_(" | (toString coefficientRing X) | ")" | (if instance(X,WeightedProjectiveVariety) then toString toSequence flatten degrees ring ideal X else "^" | (toString shape X));
    "projectiveVariety(" | (toExternalString ring ambient X) | "/" | (toString ideal X) | ")"
);

ideal MultiprojectiveVariety := X -> X#"idealVariety";

ring MultiprojectiveVariety := X -> (
    if X#"ringVariety" =!= null then return X#"ringVariety";
    I := ideal X;
    R := (ring I)/I;
    if not (isPolynomialRing R or I.cache.QuotientRing === R) then error "internal error encountered";
    X#"ringVariety" = R
);

coefficientRing MultiprojectiveVariety := X -> coefficientRing ring ideal X;

ambient MultiprojectiveVariety := (cacheValue "ambient") (X -> if ideal X == 0 then X else projectiveVariety ring ideal X);

dim MultiprojectiveVariety := X -> (
    if X#"dimVariety" =!= null then return X#"dimVariety";
    R := ring ideal X;
    I := ideal X;
    X#"dimVariety" = max(dim I - (# heft R),-1)
);

codim MultiprojectiveVariety := {} >> o -> X -> sum(X#"dimAmbientSpaces") - (dim X);

multidegree MultiprojectiveVariety := X -> (
    if X#"multidegree" =!= null then return X#"multidegree";
    X#"multidegree" = if dim X == -1 then 0_(degreesRing ring ideal X) else multidegree ideal X
);

degree MultiprojectiveVariety := X -> getMultidegree(multidegree X, X#"dimAmbientSpaces");

degree WeightedProjectiveVariety := X -> if dim X == 0 then degree image segreEmbedding X else degree ideal X;

projections = method();
projections MultiprojectiveVariety := X -> (
    if X#"projections" =!= null then return X#"projections";
    X#"projections" = apply(X#"multigens",x -> legacyRationalMap(sub(matrix{x},ring X),Dominant=>"notSimplify"))
);

projectionMaps = method();
projectionMaps MultiprojectiveVariety := (cacheValue "projection maps") (X -> apply(projections X,f -> rationalMap(multirationalMap f,Dominant=>true)));

segre MultiprojectiveVariety := (cacheValue "SegreMap") (X -> segre ring X);

segre WeightedProjectiveVariety := (cacheValue "SegreMap") (X -> (  -- straightening out
    d := lcm flatten degrees ring ideal X;
    legacyRationalMap(ideal(1_(ring X)),{d})
));

segreEmbedding = method();
segreEmbedding MultiprojectiveVariety := X -> (
    s := multirationalMap segre X;
    setSource(X,s)
);

generatorDegreesString = method();
generatorDegreesString MultiprojectiveVariety := X -> concatenate for l in degrees X list (toString unsequence toSequence first l) | "^" | (toString last l) | " ";
generatorDegreesTex = method();
generatorDegreesTex MultiprojectiveVariety := X -> concatenate for l in degrees X list "{" | (texMath unsequence toSequence first l) | "}^{" | (texMath last l) | "}\\ ";

describe MultiprojectiveVariety := X -> (
    n := shape X;
    (amb,texAmb) := netTexDescription ambient X;
    s := "ambient:.............. " | amb | newline;
    s = s | "dim:.................. " | (toString dim X);
    t := "\\begin{array}{ll}\\text{ambient:} & " | texAmb;
    t = t | "\\\\" | newline | "\\text{dim:} & " | (texMath dim X);
    if dim X == -1 then return netTexMath(net s,t | "\\end{array}");
    s = s | newline | "codim:................ " | (toString codim X);
    t = t | "\\\\" | newline | "\\text{codim:} & " | (texMath codim X);
    if codim X == 0 then return netTexMath(net s,t | "\\end{array}");
    s = s | newline | "degree:............... " | (toString degree X) | newline;
    t = t | "\\\\" | newline | "\\text{degree:} & " | (texMath degree X);
    if #n > 1 then (
        s = s | "multidegree:.......... " | (toString multidegree X) | newline;
        t = t | "\\\\" | newline | "\\text{multidegree:} & " | (texMath multidegree X);
    );
    s = s | "generators:........... " | generatorDegreesString(X) | newline;
    t = t | "\\\\" | newline | "\\text{generators:} & " | generatorDegreesTex(X);
    purity := X == top X;
    s = s | "purity:............... " | toString(purity);
    t = t | "\\\\" | newline | "\\text{purity:} & \\text{" | toString(purity) | "}";
    if purity then (
        s = s | newline | "dim sing. l.:......... " | toString(dim singularLocus X);
        t = t | "\\\\" | newline | "\\text{dim sing. l.:} & " | (texMath dim singularLocus X);
        if dim singularLocus X >= 0 then (
            s = s | newline | "gens sing. l.:........ " | generatorDegreesString(singularLocus X);
            t = t | "\\\\" | newline | "\\text{gens sing. l.:} & " | generatorDegreesTex(singularLocus X);
        );
    );
    if #n > 1 then (
        s = s | newline | "Segre embedding:...... " | "map to PP^" | toString(numgens target segre X -1);
        t = t | "\\\\" | newline | "\\text{Segre embedding:} & \\text{map to }\\mathbb{P}^{" | (texMath(numgens target segre X -1)) | "}";
        N := product apply(n, i -> i+1) -1;
        if numgens target segre X -1 < N then (
            s = s | " ⊂ PP^" | (toString N);
            t = t | "\\subset\\mathbb{P}^{" | (texMath N) | "}";
        );
    );
    netTexMath(net s,t | "\\end{array}")
);

isPresumedRationalNormalCurve = method();
isPresumedRationalNormalCurve EmbeddedProjectiveVariety := C -> (
    degs := flatten degrees ideal C;
    if max degs > 2 then return false;
    d1 := number(degs, i -> i == 1);
    d2 := number(degs, i -> i == 2);
    n := (dim ambient C) - d1;
    if d2 != binomial(n,2) then return false;
    if dim C != 1 then return false;
    if degree C != n then return false;
    if sectionalGenus C != 0 then return false;
    if n <= 3 then (
        if d1 > 0 then C = (parametrize linearSpan C)^^ C;
        return dim singularLocus C == -1;
    );
    true
);

commonNameRationalNormalCurve = method();
commonNameRationalNormalCurve EmbeddedProjectiveVariety := C -> commonNameRationalNormalCurve(C,true);
commonNameRationalNormalCurve (EmbeddedProjectiveVariety,Boolean) := (C,withArticle) -> (
    if not isPresumedRationalNormalCurve C then error "expected a rational normal curve";
    d := degree C;
    if withArticle then return ((if d == 2 then "an " else "a ") | commonNameRationalNormalCurve(C,false));
    if d == 1 then return "line";
    if d == 2 then return "irreducible conic curve";
    if d == 3 then return "twisted cubic curve";
    "rational normal curve of degree " | (toString d)
);

netTexDescription = method(Options => {"UseName" => false, "Ambient" => true, "Short" => false, "GeneratorDegrees" => true, "NumericalInvariants" => null, "Indent" => -1});
netTexDescription MultiprojectiveVariety := o -> X -> (
    if o#"UseName" and hasAttribute(X,ReverseDictionary) then return (toString getAttribute(X,ReverseDictionary),texMath getAttribute(X,ReverseDictionary));
    if o#"Short" then (
        if X.cache#?"displayExpression" then return X.cache#"displayExpression";
    ) else (
        if X.cache#?"customNetTexDescription" then return X.cache#"customNetTexDescription";
    );
    local netStr; local texStr;
    n := shape X;
    if #n == 0 or min n < 0 then (
        netStr = "empty scheme";
        texStr = "\\emptyset";
        return (netStr,texStr);
    );
    if instance(X,GrassmannianVariety) then (
        netStr = "GG(" | (toString X#"dimLinearSpaces") | "," | (toString dim X#"ProjectiveSpace") | ")";
        texStr = "\\mathbb{G}(" | (texMath X#"dimLinearSpaces") | "," | (texMath X#"ProjectiveSpace") | ")";
        if o#"Ambient" and (not o#"Short") and codim X > 0 then (
            (netAmbG,texAmbG) := netTexDescription ambient X;
            netStr = netStr | " ⊂ " | netAmbG;
            texStr = texStr | "\\subset " | texAmbG;
        );
        return (netStr,texStr);
    );
    if codim X == 0 then (
        if instance(X,WeightedProjectiveVariety) then (
            a := toSequence flatten degrees ring ideal X;
            netStr = "PP" | (toString a);
            texStr = "\\mathbb{P}" | (texMath a);
            return (netStr,texStr);
        );
        netStr = "PP^" | (toString first n);
        texStr = "\\mathbb{P}^{" | (texMath first n) | "}";
        for i from 1 to #n-1 do (
            netStr = netStr | " x PP^" | (toString n_i);
            texStr = texStr | "\\times\\mathbb{P}^{" | (texMath n_i) | "}";
        );
        return (netStr,texStr);
    );
    netAmb := str -> (
        if not o#"Ambient" then return "";
        nAmb := first netTexDescription(ambient X,"Short"=>o#"Short");
        if str === "" then return nAmb;
        if str === "in" then return (" in " | nAmb);
        if str === "of" then return (" of " | nAmb);
        ""
    );
    texAmb := str -> (
        if not o#"Ambient" then return "";
        tAmb := last netTexDescription(ambient X,"Short"=>o#"Short");
        if str === "" then return tAmb;
        if str === "in" then return ("\\text{ in }" | tAmb);
        if str === "of" then return ("\\text{ of }" | tAmb);
        ""
    );
    if dim X == -1 then (
        if o#"Ambient" then (
            netStr = "empty subscheme" | netAmb("of");
            texStr = "\\emptyset \\subseteq " | texAmb("");
        ) else (
            netStr = "empty scheme";
            texStr = "\\emptyset";
        );
        return (netStr,texStr);
    );
    if isPoint X then (
        if o#"Short" then (
            netStr = "a point" | netAmb("in");
            texStr = "\\text{a point}" | texAmb("in");
        ) else (
            netStr = "point of coordinates " | (toString coordinates X) | netAmb("in");
            texStr = "\\text{point of coordinates }" | (texMath coordinates X) | texAmb("in");
        );
        return (netStr,texStr);
    );
    if dim X == 0 and X.cache#?"Support" and X.cache#"Support" === X then (
        netStr = (toString degree X) | " points" | netAmb("in");
        texStr = (texMath degree X) | "\\text{ points}" | texAmb("in");
        return (netStr,texStr);
    );
    if # degrees X == 1 and first first degrees X === {1} and last first degrees X == codim X then (
        if dim X == 1 then (
            netStr = "line" | netAmb("in");
            texStr = "\\text{line}" | texAmb("in");
            return (netStr,texStr);
        );
        if dim X == 2 then (
            netStr = "plane" | netAmb("in");
            texStr = "\\text{plane}" | texAmb("in");
            return (netStr,texStr);
        );
        if codim X == 1 then (
            netStr = "hyperplane" | netAmb("in");
            texStr = "\\text{hyperplane}" | texAmb("in");
            return (netStr,texStr);
        );
        netStr = (toString dim X) | "-dimensional linear subvariety" | netAmb("of");
        texStr = (texMath dim X) | "\\text{-dimensional linear subvariety}" | texAmb("of");
        return (netStr,texStr);
    );
    withGeneratorDegrees := o#"GeneratorDegrees" and (not o#"Short");
    varHeader := "";
    if not o#"Short" then (
        if X.cache#?"singularLocus" and (X.cache#"singularLocus")#"dimVariety" === -1 then (
            varHeader = varHeader | "smooth ";
        ) else if X.cache#?"FiniteNumberOfNodes" and X.cache#"FiniteNumberOfNodes" > 0 then (
            varHeader = varHeader | (toString X.cache#"FiniteNumberOfNodes") | "-nodal ";
        );
        if X.cache#?"rationalParametrization" and codim source X.cache#"rationalParametrization" == 0 then varHeader = varHeader | "rational ";
        if degrees X === {({2},1)} then (varHeader = varHeader | "quadric "; withGeneratorDegrees = false);
        if degrees X === {({3},1)} then (varHeader = varHeader | "cubic "; withGeneratorDegrees = false);
        if degrees X === {({4},1)} then (varHeader = varHeader | "quartic "; withGeneratorDegrees = false);
        if degrees X === {({5},1)} then (varHeader = varHeader | "quintic "; withGeneratorDegrees = false);
    );
    withNumericalInvariants := if o#"NumericalInvariants" =!= null then o#"NumericalInvariants" else instance(X,EmbeddedProjectiveVariety) and (dim X == 1 or dim X == 2) and codim X >= 2 and X.cache#?"top" and X === top X;
    withNumericalInvariants = withNumericalInvariants and (not o#"Short");
    dimensionalDescription := () -> (
        s := {"curve","surface","threefold","fourfold","fivefold","sixfold"}_(dim X - 1);
        netStr = varHeader | s | netAmb("in");
        texStr = "\\text{" | varHeader | s | "}" | texAmb("in");
        if withNumericalInvariants then (
            genStr := if dim X == 1 then " and arithmetic genus " else " and sectional genus ";
            netStr = netStr | " of degree " | (toString degree X) | genStr | (toString sectionalGenus X);
            texStr = texStr | "\\text{ of degree }" | (texMath degree X) | "\\text{" | genStr | "}" | (texMath sectionalGenus X);
        );
    );
    if dim X == 1 then (
        if (not o#"Short") and instance(X,EmbeddedProjectiveVariety) and isPresumedRationalNormalCurve X then (
            netStr = commonNameRationalNormalCurve(X,false) | netAmb("in");
            texStr = "\\text{" | commonNameRationalNormalCurve(X,false) | "}" | texAmb("in");
            return (netStr,texStr);
        );
        dimensionalDescription();
    ) else if dim X == 2 then (
        dimensionalDescription();
    ) else if codim X == 1 then (
        netStr = varHeader | "hypersurface" | netAmb("in");
        texStr = "\\text{" | varHeader | "hypersurface}" | texAmb("in");
    ) else if (not o#"Short") and codim X == sum(degrees X,last) then (
        netStr = varHeader | "complete intersection" | netAmb("in") | (if withGeneratorDegrees then " of type " | (generatorDegreesString X) else "");
        texStr = "\\text{" | varHeader | "complete intersection}" | texAmb("in") | (if withGeneratorDegrees then "\\text{ of type }" | (generatorDegreesTex X) else "");
        return (netStr,texStr);
    ) else if member(dim X,{3,4,5,6}) then (
        dimensionalDescription();
    ) else (
        netStr = varHeader | (toString dim X) | "-dimensional subvariety" | netAmb("of");
        texStr = (if varHeader === "" then "" else "\\text{" | varHeader | "}") | (texMath dim X) | "\\text{-dimensional subvariety}" | texAmb("of");
    );
    if not withGeneratorDegrees then return (netStr,texStr);
    multi := if #n == 1 then "" else "multi-";
    indent := if o#"Indent" < 0 then " " else (newline | concatenate(o#"Indent" : " "));
    if # degrees X == 1 then (
        netD := toString unsequence toSequence first first degrees X;
        texD := texMath unsequence toSequence first first degrees X;
        r := last first degrees X;
        if r == 1 then (
            netStr = netStr | indent | "defined by a " | multi | "form of " | multi | "degree " | netD;
            texStr = texStr | "\\text{ defined by a " | multi | "form of " | multi | "degree }" | texD;
        ) else (
            netStr = netStr | indent | "cut out by " | (toString r) | " hypersurfaces of " | multi | "degree " | netD;
            texStr = texStr | "\\text{ cut out by }" | (texMath r) | "\\text{ hypersurfaces of " | multi | "degree }" | texD;
        );
        return (netStr,texStr);
    );
    netStr = netStr | indent | "cut out by " | (toString sum(degrees X,last)) | (" hypersurfaces of " | multi | "degrees ") | (generatorDegreesString X);
    texStr = texStr | "\\text{ cut out by }" | (texMath sum(degrees X,last)) | ("\\text{ hypersurfaces of " | multi | "degrees }") | (generatorDegreesTex X);
    (netStr,texStr)
);

? MultiprojectiveVariety := X -> (
    (n,t) := netTexDescription X;
    netTexMath(net n,t)
);

degrees MultiprojectiveVariety := (cacheValue "degreesGensIdeal") (X -> sort pairs tally degrees ideal X);

shape MultiprojectiveVariety := X -> X#"dimAmbientSpaces";

singularLocus MultiprojectiveVariety := (cacheValue "singularLocus") (X -> (
    if X.cache#?"top" then if X != top X then error "expected an equidimensional projective variety";
    if instance(X,EmbeddedProjectiveVariety) and X.cache#?"nonSaturatedSingularLocus" then return projectiveVariety(saturate ideal singularLocus(X,Saturate=>false),MinimalGenerators=>false,Saturate=>false);
    I := ideal X;
    projectiveVariety(I + minors(codim X,jacobian I,Strategy=>Cofactor),MinimalGenerators=>true,Saturate=>true)
));

singularLocus (EmbeddedProjectiveVariety,Option) := (X,opt) -> (
    if first toList opt =!= Saturate then error "Saturate is the only available option for singularLocus(EmbeddedProjectiveVariety)";
    if (last opt) or X.cache#?"singularLocus" then return singularLocus X;
    if X.cache#?"nonSaturatedSingularLocus" then return X.cache#"nonSaturatedSingularLocus";
    if X.cache#?"top" then if X != top X then error "expected an equidimensional projective variety";
    I := ideal X;
    X.cache#"nonSaturatedSingularLocus" = projectiveVariety(I + minors(codim X,jacobian I,Strategy=>Cofactor),MinimalGenerators=>true,Saturate=>false)
);

top MultiprojectiveVariety := (cacheValue "top") (X -> (
    T := top ideal X;
    if T == ideal X then X else projectiveVariety(T,MinimalGenerators=>true,Saturate=>false)
));

decompose MultiprojectiveVariety := {} >> o -> X -> (
    if X.cache#?"Decomposition" then return X.cache#"Decomposition";
    X.cache#"Decomposition" = apply(decompose ideal X,D -> projectiveVariety(D,MinimalGenerators=>true,Saturate=>false))
);

support MultiprojectiveVariety := (cacheValue "Support") (X -> (
    I := radical ideal X;
    if I === ideal X then return X;
    projectiveVariety(I,Saturate=>false)
));

MultiprojectiveVariety == MultiprojectiveVariety := (X,Y) -> (
    if ring ideal X =!= ring ideal Y then error "expected varieties in the same ambient space";
    if X === Y or ideal X === ideal Y then return true;
    if dim X != dim Y then return false;
    ideal X == ideal Y
);

SchubertCycle22 = X -> (
    if instance(X,GrassmannianVariety) then (
        k := X#"dimLinearSpaces";
        a := {2,2}|toList(k-1:0);
        return schubertCycle(a,X,Standard=>true);
    );
    makeSubvariety(SchubertCycle22(GG X),X,Verify=>true)
);

skewMatrixOfLinearSectionOfG14 = (cacheValue "skewMatrixOfLinearSectionOfG14") (X -> (
    K := coefficientRing X;
    R := ring ambient X;
    q := mingens ideal X;
    if not(numColumns q == 5 and all(flatten entries q,g -> degree g == {2})) then error "expected a linear section of GG(1,4)";
    S := syz q;
    S = S_(select(numColumns S,i -> (degrees source S)_i == {3}));
    if numColumns S != 5 then error "expected a linear section of GG(1,4)";
    co := (b,j,k) -> coefficient(R_k,S_(b,j));
    local r;
    E := matrix(K,flatten flatten for i to 4 list for j from i to 4 list for k to numgens R - 1 list (
        r = new MutableList from (25:0_K);
        for b to 4 do (r#(5*i+b) = r#(5*i+b) + co(b,j,k); r#(5*j+b) = r#(5*j+b) + co(b,i,k));
        toList r
    ));
    N := gens ker E;
    if numColumns N == 0 then error "expected a linear section of GG(1,4)";
    C := matrix pack(5,flatten entries(if numColumns N == 1 then N else N * random(K^(numColumns N),K^1)));
    if det C == 0 then error "internal error encountered: unable to find a skew-symmetric matrix of linear syzygies";
    A := sub(C,R) * S;
    if A + transpose A != 0 then error "internal error encountered: unable to find a skew-symmetric matrix of linear syzygies";
    A
));

SchubertCycle22OnLinearSectionOfG14 = X -> (
    -- the rho-planes are formed by the lines in P(V_3), where V_3 is isotropic for the forms vanishing on the span of X in P(wedge^2 V_5);
    -- for a quintic del Pezzo fourfold V_3 is spanned by the kernels of the pencil of these forms (Todd's result: there is exactly one rho-plane; Roth, "Algebraic varieties with canonical curve section", p. 95)
    if not((dim X == 4 or dim X == 5 or dim X == 6) and codim X == 3 and degree X == 5) then error "expected dimension of quintic del Pezzo variety to be 4, 5, or 6";
    K := coefficientRing X;
    R := ring ambient X;
    A := skewMatrixOfLinearSectionOfG14 X;
    ind := flatten for j from 1 to 4 list for i from 0 to j-1 list (i,j);
    W := lift(last coefficients(matrix{apply(ind,ij -> A_ij)},Monomials=>vars R),K);
    if rank W != numgens R then error "expected a linear section of GG(1,4) that is not a cone";
    F := gens ker W;
    skewForm := w -> (Om := mutableMatrix(K,5,5); for t to 9 do (Om_(ind#t) = w_(t,0); Om_(reverse ind#t) = -w_(t,0)); matrix Om);
    local V3;
    if numColumns F == 0 then V3 = random(K^5,K^3);
    if numColumns F == 1 then (
        om := skewForm F;
        u := random(K^5,K^1);
        V3 = (gens ker om) | u | ((gens ker(transpose u * om)) * random(K^4,K^1));
    );
    if numColumns F == 2 then V3 = (gens ker skewForm F_{0}) | (gens ker skewForm F_{1}) | (gens ker skewForm(F_{0}+F_{1}));
    if rank V3 != 3 then error "error occurred trying to pick rho-plane in del Pezzo variety";
    w2 := matrix apply(ind,ij -> apply({(0,1),(0,2),(1,2)},ab -> V3_(ij_0,ab_0)*V3_(ij_1,ab_1) - V3_(ij_1,ab_0)*V3_(ij_0,ab_1)));
    Z := (gens ker(transpose W | w2))^(toList(0..numgens R - 1));
    P := projectiveVariety(ideal((vars R) * gens ker transpose Z),MinimalGenerators=>true,Saturate=>false);
    if not (dim P == 2 and degree P == 1 and isSubset(P,X)) then error "error occurred trying to pick rho-plane in del Pezzo variety";
    P
);

-- Previous version of SchubertCycle22OnLinearSectionOfG14 (until December 2026), which computes the Fano scheme of planes of a del Pezzo fourfold:
-- SchubertCycle22OnLinearSectionOfG14 = X -> (
--     if dim X == 6 then (
--         J := parametrize random(1,0_X);
--         return J SchubertCycle22OnLinearSectionOfG14(J^^ X);
--     );
--     if dim X == 5 then (
--         p := pointOnLinearSectionOfG14 X;
--         V := coneOfLines(X,p);
--         j := parametrize linearSpan V;
--         h := (rationalMap(j^^ p))|(j^^ V);
--         return j h^* dual top singularLocus(projectiveVariety(dualVariety ideal image h,MinimalGenerators=>false,Saturate=>false),Saturate=>false);
--     );
--     if dim X == 4 then ( -- Todd's result: a quintic del Pezzo fourfold contains exactly one rho-plane (Roth, "Algebraic varieties with canonical curve section", p. 95)
--         planes := Fano(2,X); Y := null;
--         if not(dim planes == 1 and degree planes == 5 and genera ideal planes == {-1,4}) then (
--             <<"-- re-executing Fano(2,...,AffineChartGrass=>true)"<<endl;
--             f := rationalMap {for i to 7 list random(1,ring ambient X)};
--             Y = f^^ X;
--             planes = Fano(2,Y);
--             if not(dim planes == 1 and degree planes == 5 and genera ideal planes == {-1,4}) then error "error occurred trying to pick rho-plane in del Pezzo fourfold";
--         );
--         l := parametrize linearSpan planes;
--         P := Fano(l((l^^planes)\top(l^^ planes)) % ambientVariety planes);
--         if Y =!= null then P = (inverse f)^^ P;
--         if not (dim P == 2 and degree P == 1 and isSubset(P,X)) then error "error occurred trying to pick rho-plane in del Pezzo fourfold";
--         return P;
--     );
--     error "expected dimension of quintic del Pezzo variety to be 4, 5, or 6";
-- );

parametrize MultiprojectiveVariety := (cacheValue "rationalParametrization") (X -> (
    inv := if X#?InverseMethod then X#InverseMethod else inverse;
    if dim X == -1 then error "expected a non-empty variety";
    if X.cache#?"top" then if X != top X then error "expected an equidimensional variety";
    if instance(X,WeightedProjectiveVariety) then (
        setParametrizationOfWeightedProjectiveSpace ambient X;
        if not (ambient X).cache#?"rationalParametrization" then error("not implemented yet: parametrization of "|toString(? ambient X));
        g0 := (parametrize ambient X)||X;
        return (parametrize source g0) * g0;
    );
    if # X#"dimAmbientSpaces" != 1 then (
        f := parametrizeWithAnEmbeddedProjectiveVariety X;
        return (parametrize source f) * f;
    );
    -- linear varieties
    if codim X == 0 then return 1_X;
    if degree X == 1 then (
        N := mingens kernel transpose sub(last coefficients(gens ideal X,Monomials=>gens ring ambient X),coefficientRing X);
        R := ring projectiveVariety(dim X,coefficientRing X);
        return multirationalMap legacyRationalMap map(R,ring X,(vars R) * (transpose N));
    );
    -- zero-dimensional varieties (hidden to the user)
    if dim X == 0 then return inv multirationalMap legacyRationalMap(sub(matrix{{random(1,ring ambient X),random(1,ring ambient X)}},ring X),Dominant=>true);
    -- Grassmannians
    if instance(X,GrassmannianVariety) then return inv(rationalMap SchubertCycle22 X,Verify=>-1);
    if isGrass X then return inv((rationalMap SchubertCycle22 X)|X,Verify=>-1);
    -- quadrics
    if degree X == 2 then return inv(multirationalMap legacyRationalMap(trim sub(ideal point X,ring X),1),Verify=>-1);
    -- linear span
    if codim linearSpan X > 0 then (g := (parametrize linearSpan X)||X; return (parametrize source g) * g);
    -- Severi varieties (in particular, varieties projectively equivalent to G(1,5))
    if ((dim X == 4 and dim ambient X == 8 and degree X == 6) or
        (dim X == 8 and dim ambient X == 14 and degree X == 14) or
        (dim X == 16 and dim ambient X == 26 and degree X == 78)) and
       degrees X == {({2},dim ambient X +1)}
    then return inv(multirationalMap legacyRationalMap(trim sub((ideal X) + secantCone(toList coordinates point linearSpan {point X,point X},ideal X),ring X),1),Verify=>-1);
    -- cubic scrolls (this makes the function "===>" work with del Pezzo fivefolds and del Pezzo sixfolds in every characteristic)
    if codim X == 2 and degree X == 3 and sectionalGenus X == 0 then (
        if dim X == 2 then (
            dirLine := dual top singularLocus(projectiveVariety(dualVariety ideal X,MinimalGenerators=>false,Saturate=>false),Saturate=>false);
            rulLine := (X * tangentSpace(X,point dirLine))\dirLine;
            hX2 := inv(multirationalMap legacyRationalMap sub(ideal rulLine,ring X),Verify=>-1);
            return sendFewPoints(projectiveVariety ideal submatrix(vars ring source hX2,{0,1}),baseLocus hX2) * hX2;
        );
        if dim X == 3 then (
            hX3 := multirationalMap({segre projectiveVariety({2,1},coefficientRing X)},ambient X) * (inv legacyRationalMap flatten entries syz gens ideal X);
            return check multirationalMap((parametrize projectiveVariety({2,1},coefficientRing X)) * hX3,X);
        );
    );
    -- minimal degree varieties
    if degree X == codim X + 1 and sectionalGenus X == 0
    then return inv(multirationalMap legacyRationalMap trim sub(ideal linearSpan apply(degree X -1,i -> point X),ring X),Verify=>-1);
    -- del Pezzo fourfolds, fivefolds, and sixfolds
    if (dim X == 4 or dim X == 5 or dim X == 6) and codim X == 3 and degree X == 5 and sectionalGenus X == 1
    then return inv(multirationalMap legacyRationalMap sub(ideal SchubertCycle22OnLinearSectionOfG14 X,ring X),Verify=>-1);
    -- complete intersections of two quadrics
    if codim X == 2 and degree X == 4 and sectionalGenus X == 1
    then return inv(multirationalMap legacyRationalMap(sub(ideal line X,ring X),1),Verify=>-1);
    -- some special Fano fourfolds
    if dim X == 4 and codim X == 5 and degree X == 12 and sectionalGenus X == 7
    then return inv(multirationalMap legacyRationalMap(sub(ideal tangentSpace(X,point X),ring X),1),Verify=>-1);
    if dim X == 4 and codim X == 6 and degree X == 14 and sectionalGenus X == 8
    then return inv(multirationalMap legacyRationalMap(sub(ideal (point X + tangentSpace(X,point X)),ring X),1),Verify=>-1);
    if dim X == 4 and codim X == 7 and degree X == 16 and sectionalGenus X == 9
    then return inv(multirationalMap legacyRationalMap(sub(ideal (line X + tangentSpace(X,point X)),ring X),1),Verify=>-1);
    if dim X == 4 and codim X == 8 and degree X == 18 and sectionalGenus X == 10 then (
        Conic := {}; t := 0;
        while #Conic <= 1 and t <= 14 do (
            Conic = select(decompose coneOfLines(X,point X),l -> dim l == 1 and degree l == 1);
            t = t+1;
        );
        if #Conic <= 1 then error "failed to find reducible conic on fourfold of genus 10 (15 attempts performed); try executing again";
        Conic = Conic_0 + Conic_1;
        return inv(multirationalMap legacyRationalMap(sub(ideal (Conic + tangentSpace(X,point X)),ring X),1),Verify=>-1);
    );
    error("not (yet) able to parametrize "|toString(? X)|" defined over "|toString(coefficientRing X));
));

parametrizeWithAnEmbeddedProjectiveVariety = (cacheValue "parameterizedWithAnEmbeddedProjectiveVariety") (X -> (
    local G;
    if # X#"dimAmbientSpaces" == 1
    then G = 1_X
    else (
        t := local t;
        g := parametrizeProductOfProjectiveSpaces(ring ambient X,t);
        G = (multirationalMap(apply(projections ambient X,p -> legacyRationalMap(g * (map p),Dominant=>"notSimplify")),ambient X))||X;
    );
    degs := degrees ideal source G;
    if (#degs>0 and all(degs,d -> d == {1})) then G = (parametrize ring source G) * G;
    G
));

point (MultiprojectiveVariety,Boolean) := (X,b) -> (
    if # X#"dimAmbientSpaces" == 1 and
       (not X.cache#?"rationalParametrization") and
       (not X.cache#?"parameterizedWithAnEmbeddedProjectiveVariety") and
       (codim X == 0 or any(degrees ideal X,d -> d != {1}))
    then return projectiveVariety(point(ideal X,b),MinimalGenerators=>false,Saturate=>false);
    f := if X.cache#?"rationalParametrization"
         then X.cache#"rationalParametrization"
         else parametrizeWithAnEmbeddedProjectiveVariety X;
    p := f projectiveVariety(point(ideal source f,false),MinimalGenerators=>false,Saturate=>false);
    if b then if not (isPoint p and isSubset(p,X)) then error("something went wrong in trying to pick a random "|toString(coefficientRing X)|"-rational point on the variety");
    return p;
);
point MultiprojectiveVariety := X -> (
    p := point(X,true);
    if isSubvariety X then p = makeSubvariety(p,ambientVariety X,Verify=>false);
    return p;
);

point (MultiprojectiveVariety,VisibleList) := (X,l) -> (
    if # shape X == 1 and # l == numgens ring ideal X and # l > 1 then return point(X,{l});
    if # l != # shape X then error("expected "|(toString # shape X)|" lists of coefficients");
    F := apply(projections ambient X,matrix);
    p := projectiveVariety sum for i to #l-1 list minors(2,(F_i || matrix {toList l_i}));
    if not isPoint p then error "the output of point(MultiprojectiveVariety,List) is not a point";
    if not isSubset(p,X) then error "the point does not belong to the variety";
    if isSubvariety X then p = makeSubvariety(p,ambientVariety X,Verify=>false);
    return p;
);

point WeightedProjectiveVariety := X -> (
    if codim X > 0 then (
        try parametrize ambient X;
        if (ambient X).cache#?"rationalParametrization" then (
            return (parametrize ambient X) point((parametrize ambient X)^* X);
        ) else (
            return (segreEmbedding X)^* point image segreEmbedding X;
        );
    );
    a := flatten degrees ring ideal X;
    n := #a-1;
    p := apply(n+1,i -> random coefficientRing X);
    x := gens ring X;
    P := projectiveVariety ideal flatten for k to n list for i to n list ((p_i)^(a_k) * (x_k)^(a_i) - (p_k)^(a_i) * (x_i)^(a_k));
    if dim P != 0 then error "internal error encountered: expected a point";
    P.cache#"isPoint" = true;
    P.cache#"coordinates" = new Array from p;
    P
);

point (WeightedProjectiveVariety,VisibleList) := (X,p) -> (
    n := dim ambient X;
    if # p == n + 1 and # p > 1 then return point(X,{p});
    a := flatten degrees ring ideal X;
    x := gens ring ideal X;
    p = first p;
    P := projectiveVariety ideal flatten for k to n list for i to n list ((p_i)^(a_k) * (x_k)^(a_i) - (p_k)^(a_i) * (x_i)^(a_k));
    if dim P != 0 then error "the output of point(WeightedProjectiveVariety,List) is not a point";
    if not isSubset(P,X) then error "the point does not belong to the variety";
    if isSubvariety X then P = makeSubvariety(P,ambientVariety X,Verify=>false);
    return P;
);

pointOnLinearSectionOfG14 = X -> (
   j := parametrize projectiveVariety(ideal apply(dim X -2,i -> random(1,ring ambient X)),MinimalGenerators=>true,Saturate=>false);
   S := j^^ X;
   T := random({{2},{2},{2}},S) \ S;
   i := parametrize linearSpan T;
   L := i dual top singularLocus(projectiveVariety(dualVariety ideal(i^^ T),MinimalGenerators=>false,Saturate=>false),Saturate=>false);
   j(L * S)
);

coordinates = (cacheValue "coordinates") (p -> (
    if not isPoint p then error "expected a point";
    if instance(p,WeightedProjectiveVariety) then (
        h := parametrize p;
        if not (codim source h == 0 and dim source h == 0 and numgens ring source h == 1) then error "internal error encountered: unable to get the coordinates of the point";
        c := new Array from flatten entries sub(sub(matrix h,first gens ring source h => 1),coefficientRing h);
        if point(ambient p,c) != p then error "internal error encountered: wrong coordinates of the point"; -- provisory test
        return c;
    );
    unsequence toSequence apply(projections p,h -> new Array from flatten entries coefficients parametrize image h)
));

|- MultiprojectiveVariety := X -> coordinates X;

MultiprojectiveVariety ** MultiprojectiveVariety := (X,Y) -> productVars(X,Y);

∏ = method();
∏ List := L -> productVars L;

quotientRingMem = memoize(I -> (ring I)/I); -- this makes the product strict associative

productMem = memoize(L -> (
    if not (#L > 0 and all(L,X -> instance(X,MultiprojectiveVariety))) then error "expected a list of multi-projective varieties";
    if #L == 1 then return first L;
    K := coefficientRing first L;
    for i from 1 to #L-1 do if K =!= coefficientRing(L_i) then error "different coefficient rings encountered";
    if any(L,X -> instance(X,WeightedProjectiveVariety)) then error "not implemented yet: product of weighted projective varieties";
    n := toSequence apply(L,X -> apply(X#"dimAmbientSpaces",i->i+1));
    R := ring first first gensRing(K,join n);
    j := for i to #L list sum toList join take(n,i);
    s := for i to #L-1 list map(R,ring ideal L_i,submatrix(vars R,j_i .. j_(i+1)-1));
    W := projectiveVariety(quotientRingMem trim sum(#L,i -> s_i ideal L_i),MinimalGenerators=>false,Saturate=>false);
    W#"projections" = apply(projections W,apply(join toSequence apply(L,projections),target),(f,T) -> legacyRationalMap((map f) * (map legacyRationalMap(target f,T)),Dominant=>"notSimplify"));
    if all(L,X -> X.cache#?"euler") then W.cache#"euler" = product(L,euler);
    W
));

productVars = L -> (
    W := productMem L;
    if not (#L > 1 and all(L,X -> hasAttribute(X,ReverseDictionary) or X.cache#?"displayExpression")) then return W;
    D := apply(L,X -> if hasAttribute(X,ReverseDictionary) then netTexDescription(X,"UseName"=>true) else X.cache#"displayExpression");
    (netStr,texStr) := first D;
    for i from 1 to #L-1 do (
        netStr = netStr | " x " | first D_i;
        texStr = texStr | "\\times " | last D_i;
    );
    W.cache#"displayExpression" = (netStr,texStr);
    W
);

MultiprojectiveVariety ^ ZZ := (X,n) -> (
    if n < 0 then error "expected a nonnegative integer";
    if n == 0 then return projectiveVariety((coefficientRing X)[],Saturate=>false);
    productVars toList(n : X)
);

ZZ * MultiprojectiveVariety := (n,X) -> (
    if n < 0 then error "expected a nonnegative integer";
    makeSubvariety(projectiveVariety gens saturate (idealOfSubvariety X)^n,ambientVariety X)
);

MultiprojectiveVariety + MultiprojectiveVariety := (X,Y) -> ⋃ {X,Y};

⋃ = method();
⋃ List := L -> (
    if not(#L>0 and all(L,X -> instance(X,MultiprojectiveVariety))) then error "expected a list of multi-projective varieties";
    if #L == 1 then return first L;
    if not (first L).cache#?("union",L) then (
        if not same apply(L,ambient) then error "expected varieties in the same ambient multi-projective space";
        (first L).cache#("union",L) = projectiveVariety(intersect apply(L,ideal),MinimalGenerators=>true,Saturate=>false);
    );
    makeSubvariety((first L).cache#("union",L),L)
);

MultiprojectiveVariety \ MultiprojectiveVariety := (X,Y) -> (
    if X.cache#?("difference1",Y) then return X.cache#("difference1",Y);
    if ring ideal X =!= ring ideal Y then error "expected varieties in the same ambient multi-projective space";
    X.cache#("difference1",Y) = projectiveVariety(quotient(ideal X,ideal Y,MinimalGenerators=>true),MinimalGenerators=>false,Saturate=>false)
);

MultiprojectiveVariety \\ MultiprojectiveVariety := (X,Y) -> (
    if X.cache#?("difference2",Y) then return X.cache#("difference2",Y);
    if ring ideal X =!= ring ideal Y then error "expected varieties in the same ambient multi-projective space";
    X.cache#("difference2",Y) = projectiveVariety(saturate(ideal X,ideal Y,MinimalGenerators=>true),MinimalGenerators=>false,Saturate=>false)
);

MultiprojectiveVariety * MultiprojectiveVariety := (X,Y) -> ⋂ {X,Y};

⋂ = method();
⋂ List := L -> (
    if not(#L>0 and all(L,X -> instance(X,MultiprojectiveVariety))) then error "expected a list of multi-projective varieties";
    if #L == 1 then return first L;
    if not (first L).cache#?("intersection",L) then (
        if not same apply(L,ambient) then error "expected varieties in the same ambient multi-projective space";
        (first L).cache#("intersection",L) = projectiveVariety(sum apply(L,ideal),MinimalGenerators=>true,Saturate=>true);
    );
    makeSubvariety((first L).cache#("intersection",L),L)
);

isSubset (MultiprojectiveVariety,MultiprojectiveVariety) := (X,Y) -> (
    if (ideal X).cache#?("isSubsetAsVarietyOf",ideal Y) then return (ideal X).cache#("isSubsetAsVarietyOf",ideal Y);
    if ring ideal X =!= ring ideal Y then error "expected varieties in the same ambient multi-projective space";
    if X === Y then return (ideal X).cache#("isSubsetAsVarietyOf",ideal Y) = true;
    (ideal X).cache#("isSubsetAsVarietyOf",ideal Y) = isSubset(ideal Y,ideal X)
);

fiberProductInt = (phi,psi) -> (
    if target phi =!= target psi then error "expected two morphisms with the same target";
    if not isMorphism phi then <<"--warning: the first map is not a morphism"<<endl;
    if not isMorphism psi then <<"--warning: the second map is not a morphism"<<endl;
    ambX := projectiveVariety ambient source phi;
    ambY := projectiveVariety ambient source psi;
    ambXxY := ambX ** ambY;
    R := ring ambXxY;
    n := numgens ring ambX -1;
    sx := map(R,ring ambX,submatrix(vars R,{0..n}));
    sy := map(R,ring ambY,submatrix'(vars R,{0..n}));
    I := sx ideal source phi;
    J := sy ideal source psi;
    F := apply(maps phi,f -> sx lift(toMatrix f,ring ambX));
    G := apply(maps psi,g -> sy lift(toMatrix g,ring ambY));
    Z := projectiveVariety(I + J + intersect flatten for f in F list for g in G list saturate(saturate(minors(2,f||g),ideal f),ideal g),MinimalGenerators=>true,Saturate=>true);
    Z#"projections" = apply(projections Z,projections ambXxY,(f,g) -> legacyRationalMap((map f) * (map legacyRationalMap(target f,target g)),Dominant=>"notSimplify"));
    Z
);

fiberProduct = method(TypicalValue => MultiprojectiveVariety);
fiberProduct (LegacyMultihomogeneousRationalMap,LegacyMultihomogeneousRationalMap) := (phi,psi) -> fiberProductInt(phi,psi);
fiberProduct (LegacyMultihomogeneousRationalMap,LegacyRationalMap) := (phi,psi) -> fiberProductInt(phi,psi);
fiberProduct (LegacyRationalMap,LegacyMultihomogeneousRationalMap) := (phi,psi) -> fiberProductInt(phi,psi);
fiberProduct (LegacyRationalMap,LegacyRationalMap) := (phi,psi) -> fiberProductInt(phi,psi);

euler (MultiprojectiveVariety,Option) := (X,opt) -> (
    o := toList opt;
    if not(#o == 2 and first o === Verify) then error "Verify is the only available option for euler(MultiprojectiveVariety)";
    if not instance(last o,Boolean) then error "option Verify accepts true or false";
    if X.cache#?"euler" then return X.cache#"euler";
    local e;
    if # X#"dimAmbientSpaces" == 1 then (
        if codim X == 0 then return X.cache#"euler" = numgens ring ideal X;
        e = EulerCharacteristic(ideal X,Certify=>last o,Verbose=>false);
     ) else (
        -- <<"--warning: code to be improved"<<endl;
        e = EulerCharacteristic(image segre X,Certify=>last o,Verbose=>false);
    );
    if last o then X.cache#"euler" = e;
    return e;
);

euler MultiprojectiveVariety := X -> euler(X,Verify=>true);

basisMem = (d,X) -> (
    if X.cache#?(d,"basis") then return X.cache#(d,"basis");
    J := ideal select(flatten entries gens ideal X,g -> all(degree g,d,(i,j) -> i<=j));
    if numgens J == 0 then J = sub(J,ring ideal X);
    X.cache#(d,"basis") = flatten entries gens image basis(d,J)
);

projectiveVariety (List,MultiprojectiveVariety) := o -> (d,X) -> (
    if not (# d == # shape X and all(d,i -> instance(i,ZZ))) then error("expected a list of integers of length "|toString(# shape X));
    F := basisMem(d,X);
    if #F == 0 then return ambient X;
    projectiveVariety(ideal F,Saturate=>false)
);
projectiveVariety (ZZ,MultiprojectiveVariety) := o -> (d,X) -> projectiveVariety({d},X);

random (List,MultiprojectiveVariety) := o -> (l,X) -> (
    l = deepSplice l;
    K := coefficientRing X;
    n := # X#"dimAmbientSpaces";
    if #l == n and all(l,j -> instance(j,ZZ)) then return random({l},X);
    L := pairs tally l;
    if not all(L,i -> instance(first i,List) and # first i == n and all(first i,j -> instance(j,ZZ))) then error("expected lists of integers of length "|toString(n));
    local B;
    Y := projectiveVariety ideal flatten for d in L list (
        B = basisMem(first d,X);
        if #B == 0 then error("unable to find random elements of degree "|(toString first d));
        for i from 1 to last d list sum(B,b -> (random K) * b)
    );
    if codim Y != #l then error "unable to find random elements, too many multi-degrees are given";
    return Y;
);

random (ZZ,MultiprojectiveVariety) := o -> (i,X) -> random({i},X);

random MultiprojectiveVariety := o -> X -> (
    P := ambient X;
    if P == X then return X;
    Phi := rationalMap(apply(entries diagonalMatrix toList(# shape P : 1),shape P,(d,i) -> apply(i+1,j -> random(d,ring P))),P);
    -- assert(isIsomorphism Phi);
    if # shape P == 1 then Phi^^ X else Phi X
);

MultiprojectiveVariety ** Ring := (X,K) -> (
    if not isField K then (
        if instance(K,QuotientRing) or instance(K,PolynomialRing) then if coefficientRing K === coefficientRing X then return X ** (projectiveVariety K);
        error "expected a field";
    );
    if (char coefficientRing X =!= char K and char coefficientRing X =!= 0) then error "characteristic not valid";
    R := ring projectiveVariety(shape X,K);
    if instance(X,WeightedProjectiveVariety) then R = newRing(R,Degrees=>degrees ring ideal X);
    projectiveVariety(sub(ideal X,vars R),Saturate=>false,MinimalGenerators=>true)
);

MultiprojectiveVariety ? MultiprojectiveVariety := (X,Y) -> (
    if ring ideal X =!= ring ideal Y then return incomparable;
    if X == Y then return symbol ==;
    if isSubset(X,Y) then return symbol <;
    if isSubset(Y,X) then return symbol >;
    return incomparable;
);

variety EmbeddedProjectiveVariety := ProjectiveVariety => (cacheValue "ProjOfRing") (X -> Proj ring X);

linearSpan = method();
linearSpan EmbeddedProjectiveVariety := (cacheValue "linearSpan") (X -> (
    L := select(flatten entries gens ideal X,i -> degree i == {1});
    if #L == 0 then return ambient X;
    Y := projectiveVariety(ideal L,MinimalGenerators=>true,Saturate=>false);
    if Y == X then return X else return Y;
));
linearSpan List := L -> (
    if #L == 0 then error "expected a nonempty list";
    if not all(L,X -> instance(X,EmbeddedProjectiveVariety)) then error "expected a list of embedded projective varieties";
    linearSpan ⋃ L
);

sectionalGenus = method();
sectionalGenus EmbeddedProjectiveVariety := (cacheValue "sectionalGenus") (X -> (
    if dim X <= 0 then error "expected a positive dimensional variety";
    if X.cache#?(true,"HilbertPolynomial") then return 1 - euler diff(hilbertPolynomial X,dim X -1);
    (reverse genera ideal X)_1
));

hilbertPolynomial EmbeddedProjectiveVariety := o -> ((cacheValue (o.Projective,"HilbertPolynomial")) (X -> hilbertPolynomial(ideal X,Projective=>o.Projective)));

sumUp = method();
EmbeddedProjectiveVariety ! := sumUp EmbeddedProjectiveVariety := X -> (
    if coefficientRing X === QQ then (
        p := nextPrime random(300,10000000);
        -- <<"*** reduction to char "<< p <<" ***"<<endl;
        return (X ** (ZZ/p))!;
    );
    <<"dim:.................. "<<dim X<<endl;
    <<"codim:................ "<<codim X<<endl;
    if dim X == -1 then return;
    <<"degree:............... "<<degree X<<endl;
    if codim X == 0 then return;
    if dim X >= 2 then <<"sectional genus:...... "<<sectionalGenus X<<endl;
    if dim X == 1 then <<"genus:................ "<<sectionalGenus X<<endl;
    <<"generators:........... "<<generatorDegreesString X<<endl;
    d := null;
    if # degrees X == 1 and first first degrees X >= {2} and last first degrees X >= dim ambient X +1 then <<"degree associated map: "<<toString(d = degreeMap legacyRationalMap ideal X)<<endl;
    ln := null;
    if linearSpan X == ambient X then <<"linear normality:..... "<<toString(ln = rank HH^0(OO_(variety X)(1)) == dim ambient X + 1)<<endl;
    nc := null;
    <<"connected components:. "<<toString(nc = rank HH^0(OO_(variety X)))<<endl;
    <<"purity:............... "<<X == top X<<endl;
    if X == top X then (
        <<"dim sing. l.:......... "<<dim singularLocus X<<endl;
        if dim singularLocus X >= 0 then <<"degree sing. l.:...... "<<degree singularLocus X<<endl;
        if dim singularLocus X >= 0 then <<"gens. sing. l.:....... "<<generatorDegreesString singularLocus X<<endl;
    ) else return;
    if ln === true and linearSpan X == ambient X and nc === 1 and X == top X and dim singularLocus X == -1 and dim X >= 1 and codim X > 1 and codim X == degree X - 1 then (if codim X == 3 and dim X == 2 and d === 1 then (<<"*** This is the Veronese surface in P^5 ***"<<endl) else (if dim X > 1 then <<"*** This is a rational normal scroll of dimension "<<dim X<<" and degree "<<degree X<<" in PP^"<<first shape X<<" ***"<<endl else <<"*** This is a rational normal curve of degree "<<degree X<<" in PP^"<<first shape X<<" ***"<<endl));
    if # degrees X == 1 and d === 1 then (
        <<"*** This is the base locus of a ";
        if X == top X and dim singularLocus X == -1 and nc === 1 then <<"special ";
        if last first degrees X == first shape X + 1 then <<"Cremona " else <<"birational ";
        <<"transformation of PP^"<<first shape X<<" ***"<<endl;
    );
    if codim X == 1 and X == top X then (
        <<"*** This is a";
        if dim singularLocus X == -1 then <<" smooth" else if dim singularLocus X < dim X - 3 then <<" factorial";
        <<" hypersurface of degree "<<degree X<<" in PP^"<<first shape X<<" ***"<<endl;
    );
    if codim X > 1 and X == top X and numgens ideal X == codim X then (
        <<"*** This is a";
        if dim singularLocus X == -1 then <<" smooth" else if dim singularLocus X < dim X - 3 then <<" factorial";
        <<" complete intersection of type "<<toString(toSequence flatten degrees ideal X)<<" in PP^"<<first shape X<< " ***"<<endl;
    );
    if ln === true and linearSpan X == ambient X and X == top X and dim singularLocus X == -1 and nc === 1 and codim X == 4 and dim X == 3 and degree X == 6 and d === 0 then (<<"*** This is P^1xP^1xP^1 in P^7 ***"<<endl);
);

dual EmbeddedProjectiveVariety := {} >> o -> X -> (
    if codim linearSpan X > 0 then return projectiveVariety(dualVariety ideal X,MinimalGenerators=>false,Saturate=>false); -- from Resultants
    x := local x;
    I := sub(ideal X,vars((coefficientRing X)[x_0..x_(dim ambient X)]));
    D := sub(dualvariety I,vars ring ambient X); -- from SparseResultants
    return projectiveVariety(D,MinimalGenerators=>false,Saturate=>false);
);

conormalVariety EmbeddedProjectiveVariety := o -> X -> (
    S := o.SingularLocus;
    if instance(S,EmbeddedProjectiveVariety) then S = ideal S;
    if S === null and X.cache#?"singularLocus" then S = ideal singularLocus X;
    idW := conormalVariety(ideal X,Variable=>o.Variable,Strategy=>o.Strategy,SingularLocus=>S);
    W := projectiveVariety(idW,MinimalGenerators=>true,Saturate=>false);
    W#"projections" = apply(projections W,f -> legacyRationalMap((map f) * (map legacyRationalMap(target f,ring ambient X)),Dominant=>"notSimplify"));
    return W;
);

EmbeddedProjectiveVariety ++ EmbeddedProjectiveVariety := (X,Y) -> (
    if ring ideal X =!= ring ideal Y then error "expected varieties in the same ambient projective space";
    K := coefficientRing X;
    n := dim ambient X;
    (t,x,y,z) := (local t,local x,local y,local z);
    R := K[t_0,t_1,x_0..x_n,y_0..y_n,z_0..z_n,MonomialOrder=>Eliminate (2*n+4)];
    sx := map(R,ring ambient X,{x_0..x_n});
    sy := map(R,ring ambient Y,{y_0..y_n});
    W := (sx ideal X) + (sy ideal Y) + ideal(matrix{{z_0..z_n}} - t_0*matrix{{x_0..x_n}} - t_1*matrix{{y_0..y_n}});
    I := sub(sub(ideal selectInSubring(1,gens gb W),K[z_0..z_n]),vars ring ambient X);
    projectiveVariety(I,MinimalGenerators=>true,Saturate=>false)
);

tangentSpace = method();
tangentSpace (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := (X,p) -> (
    if not isPoint p then if isPoint X then return tangentSpace(p,X);
    if not (isPoint p and isSubset(p,X)) then error "expected a point on the variety";
    I := ideal X;
    subs := apply(gens ring I,toList coordinates p,(x,s) -> x => s);
    projectiveVariety(ideal((vars ring I) * sub(jacobian I,subs)),MinimalGenerators=>true,Saturate=>false)
);

tangentCone (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := o -> (X,p) -> (
    if not isPoint p then if isPoint X then return tangentCone(p,X);
    if not (isPoint p and isSubset(p,X)) then error "expected a point on the variety";
    K := coefficientRing X;
    n := dim ambient X;
    a := toList coordinates p;
    j := 0; while a_j == 0 do j = j+1;
    A := transpose matrix{a} | submatrix'(diagonalMatrix toList(n+1:1),{j});
    t := local t;
    T := K[t_0..t_n];
    f := map(T,ring ambient X,(vars T) * (transpose A));
    I := trim f ideal X;
    -- assert(f ideal p == ideal submatrix'(vars T,{0}));
    J := (inverse f) sub(tangentCone(sub(sub(I,t_0=>1),K[t_1..t_n]),Strategy=>o.Strategy),T);
    projectiveVariety(J,MinimalGenerators=>true,Saturate=>false)
);

coneOfLines = method(TypicalValue => EmbeddedProjectiveVariety);
coneOfLines (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := (X,p) -> (
    if not isPoint p then if isPoint X then return coneOfLines(p,X);
    if not (isPoint p and isSubset(p,X)) then error "expected a point on the variety";
    K := coefficientRing X;
    n := dim ambient X;
    a := toList coordinates p;
    j := 0; while a_j == 0 do j = j+1;
    A := transpose matrix{a} | submatrix'(diagonalMatrix toList(n+1:1),{j});
    t := local t;
    T := K[t_0..t_n];
    f := map(T,ring ambient X,(vars T) * (transpose A));
    I := trim f ideal X;
    -- assert(f ideal p == ideal submatrix'(vars T,{0}));
    R := K[t_1..t_n]; Rt0 := R[t_0];
    V := (inverse f) sub(ideal flatten entries sub(last coefficients(gens sub(I,Rt0)),R),T);
    projectiveVariety(V,MinimalGenerators=>true,Saturate=>false)
);

cone EmbeddedProjectiveVariety := (cacheValue "cone") (X -> (
    K := coefficientRing X;
    n := dim ambient X;
    P := projectiveVariety(n+1,K);
    x := take(gens ring P,n+1);
    CX := projectiveVariety((map(ring P,ring ambient X,x)) ideal X,Saturate=>false);
    CX.cache#"VertexOfCone" = projectiveVariety ideal x;
    f := (Hom(CX,X)) x;
    f#"baseLocus" = CX.cache#"VertexOfCone";
    f#"isDominant" = true;
    f#"isBirational" = false;
    f
));

line = method();
line (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := (X,p) -> (
    V := coneOfLines(X,p);
    if dim V <= 0 then error("failed to find line in "|toString(? X));
    if dim V >= 2 then return linearSpan {p,point V};
    L := select(decompose V,l -> dim l == 1 and degree l == 1);
    if # L == 0 then error("failed to find line in "|toString(? X));
    randomElement L
);
line (EmbeddedProjectiveVariety,ZZ) := (X,n) -> (
    L := try line(X,point X) else null;
    for i from 1 to n-1 when L === null do (<<"-- failed attempt ["<<i<<"/"<<n<<"]"<<" to find a line in the variety, re-trying..."<<endl; L = try line(X,point X) else null);
    if L === null then error("failed attempt ["|toString(n)|"/"|toString(n)|"] to find a line in the variety: "|toString(? X));
    L
);
line EmbeddedProjectiveVariety := X -> line(X,3);

linearlyNormalEmbedding = method();
linearlyNormalEmbedding EmbeddedProjectiveVariety := X -> (
    Phi := 1_X;
    f := first factor Phi;
    d := degreeSequence f;
    if not(#factor Phi == 1 and #d == #(maps f)) then error "internal error encountered";
    if #d == 1 then return Phi;
    local I;
    for i to #d-1 do (
        I = legacyRationalMap(saturate ideal matrix(i,f),d_i);
        if numgens ambient target I -1 > dim linearSpan X then (
            I = multirationalMap legacyRationalMap(I,Dominant=>true);
            setSource(X,I);
            if dim target I == dim X then (I#"isBirational" = true; return I);
        );
    );
    error "failed to construct the embedding";
);

sendFewPoints = (X,Y) -> (
    n := X#"dimAmbientSpaces";
    K := coefficientRing X;
    if not (dim X == 0 and dim Y == 0 and degree X == degree Y and #n == 1 and n == Y#"dimAmbientSpaces" and K === coefficientRing Y) then error "internal error encountered: expected two zero-dimensional schemes of the same degree in the same projective space";
    dX := decompose X;
    dY := decompose Y;
    if not (all(dX|dY,p -> isPoint p) and #dX == degree X and #dY == degree Y) then error("cannot decompose zero-dimensional subscheme of PP^"|toString(n_0)|" into the union of rational points");
    if degree X == n_0+2 then (
        MX' := transpose matrix apply(take(dX,#dX-1),p -> toList coordinates p);
        MX' = transpose matrix apply(flatten entries solve(MX',transpose matrix{toList coordinates last dX}),entries transpose MX',(i,j) -> i*j);
        MY' := transpose matrix apply(take(dY,#dY-1),p -> toList coordinates p);
        MY' = transpose matrix apply(flatten entries solve(MY',transpose matrix{toList coordinates last dY}),entries transpose MY',(i,j) -> i*j);
        return multirationalMap legacyRationalMap(ring ambient X,ring ambient Y,(vars ring ambient X) * transpose(MY' * MX'^-1));
    );
    if degree X > n_0+2 then error("too many pairs of points of PP^"|toString(n_0)|" to be identified");
    MX := (transpose matrix apply(dX,p -> toList coordinates p)) | random(K^(n_0+1),K^(n_0-#dX+1));
    MY := (transpose matrix apply(dY,p -> toList coordinates p)) | random(K^(n_0+1),K^(n_0-#dY+1));
    multirationalMap legacyRationalMap(ring ambient X,ring ambient Y,(vars ring ambient X) * transpose(MY * MX^-1))
);

determinantalMatrixOfSegreCone = W -> (
    -- If W in PP^n has the numerical invariants of a cone with vertex PP^e, e = n-(a+1)(b+1), over
    -- PP^a x PP^b in PP^((a+1)(b+1)-1), 1 <= a <= b, this returns an (a+1)x(b+1) matrix M of linear
    -- forms with W = V(minors(2,M)) (or an error if M is not found); otherwise it returns null.
    n := dim ambient W;
    c := codim W;
    AB := select(flatten table(c,c,(i,j) -> (i+1,j+1)), (a,b) -> a <= b and a*b == c and n - (a+1)*(b+1) >= -1 and degree W == binomial(a+b,a) and degrees W == {({2},binomial(a+1,2)*binomial(b+1,2))});
    if #AB == 0 then return null;
    (a,b) := first AB;
    e := n - (a+1)*(b+1);
    err := "expected a variety projectively equivalent to a Segre product PP^a x PP^b or to a cone over it";
    -- for a general point p of W, W ∩ T_pW = A ∪ B with A = PP^a x {v}, B = {u} x PP^b (cones over them if e >= 0)
    pairThrough := p -> (
        D := decompose(W * tangentSpace(W,p));
        if not (#D == 2 and all(D,P -> degree P == 1)) then error err;
        D = sort(D,P -> dim P);
        if not (dim D_0 == a+e+1 and dim D_1 == b+e+1) then error err;
        toSequence D
    );
    P := apply(b,i -> pairThrough point W);
    -- if a = b, the families are distinguished by: A ∩ A' = vertex, A ∩ B' = cone over a point
    A1 := first first P;
    if a == b then P = {first P} | apply(drop(P,1),AB -> if dim(A1 * first AB) == e then AB else (last AB,first AB));
    As := apply(b,k -> first P_k);
    Bs := apply(a,k -> last P_k);
    if a == b and not all(drop(As,1),A -> dim(A1 * A) == e) then error err;
    -- in suitable coordinates: the linear forms vanishing on As (resp. Bs, As|Bs) are
    -- the last column (resp. the last row, the last entry h) of M
    L1 := flatten entries gens ideal linearSpan As;
    L2 := flatten entries gens ideal linearSpan Bs;
    H := flatten entries gens ideal linearSpan(As|Bs);
    if not (#L1 == a+1 and #L2 == b+1 and #H == 1) then error err;
    h := first H;
    K := coefficientRing W;
    completeBasis := L -> ( -- basis of <L> ending with h
        local E;
        for i to #L-1 do (
            E = drop(L,{i,i}) | {h};
            if rank sub(last coefficients matrix{E},K) == #L then return E;
        );
        error "internal error encountered: unable to complete a basis"
    );
    (l,m) := (completeBasis L1,completeBasis L2);
    -- the other entries are the unique linear forms y_ij with l_i*m_j - h*y_ij in the ideal of W (generated by quadrics)
    S := ring ambient W;
    Q := gens ideal W;
    mons := basis(2,S);
    coeffs := F -> sub(last coefficients(F,Monomials=>mons),K);
    A := coeffs(matrix{apply(gens S,x -> h*x)} | Q);
    C := coeffs matrix{flatten table(a+1,b+1,(i,j) -> l_i * m_j)};
    Sol := C // A;
    if A * Sol != C then error "internal error encountered: unable to divide by the hyperplane";
    M := matrix pack(b+1,flatten entries((vars S) * Sol^{0..n}));
    (QW,QM) := (coeffs Q,coeffs gens minors(2,M));
    r := rank QW;
    if not (rank sub(last coefficients(matrix{flatten entries M},Monomials=>gens S),K) == (a+1)*(b+1) and rank QM == r and rank(QW | QM) == r) then error "internal error encountered: wrong determinantal representation";
    M
);

findIsomorphism = method(Options => {Verify => true});
findIsomorphism (EmbeddedProjectiveVariety,EmbeddedProjectiveVariety) := o -> (X,Y) -> (
    verify := f -> (
        if o.Verify then (
            if not(source f === ambient X and target f === ambient Y and f X == Y and isIsomorphism f) then (
                error("failed attempt to find an isomorphism from "|toString(?X)|" to "|(if ?X ==?Y then "another of the same type" else toString(?Y)));
            );
        );
        f.cache#("directImage",X) = Y;
        f.cache#("inverseImage",Y) = X;
        f
    );
    K := coefficientRing X;
    if K =!= coefficientRing Y then error "expected varieties over the same coefficient ring";
    if dim X != dim Y then error "expected varieties of the same dimension";
    if dim ambient X != dim ambient Y then error "the ambient projective spaces must have the same dimension";
    if dim X == -1 or codim X == 0 or X === Y then return verify multirationalMap(ambient X,ambient Y);
    if degree X != degree Y then error "expected varieties of the same degree";
    if degrees X != degrees Y then error "the two varieties are not projectively equivalent";
    natMap := multirationalMap(ambient X,ambient Y); if natMap X == Y then return verify natMap;
    if dim X == 0 then return verify sendFewPoints(X,Y);
    if linearSpan X != ambient X then (
        pLX := parametrize linearSpan X; X' := pLX^^ X;
        if X.cache#?"rationalParametrization" and (not X'.cache#?"rationalParametrization")
        then X'.cache#"rationalParametrization" = check multirationalMap((parametrize X) * inverse(pLX,Verify=>true),X');
        pLY := parametrize linearSpan Y; Y' := pLY^^ Y;
        if Y.cache#?"rationalParametrization" and (not Y'.cache#?"rationalParametrization")
        then Y'.cache#"rationalParametrization" = check multirationalMap((parametrize Y) * inverse(pLY,Verify=>true),Y');
        phi := inverse(pLX,Verify=>false) * findIsomorphism(X',Y',Verify=>false) * pLY;
        L := flatten entries gens ideal linearSpan X;
        Phi := legacyRationalMap(ring ambient X,ring ambient Y,
               apply(flatten entries lift(matrix first factor phi,ring ambient X),
               e -> e + sum(L,w -> (random K)*w)));
        return verify multirationalMap Phi;
    );
    -- cones over Segre products PP^a x PP^b, via their determinantal representations
    -- (if this fails, e.g. for twisted forms over non-closed fields, the general method below is used)
    MX := null; MY := null;
    MX = try determinantalMatrixOfSegreCone X;
    MY = if MX =!= null then try determinantalMatrixOfSegreCone Y;
    if MX =!= null and MY =!= null then (
        n := dim ambient X;
        -- invertible matrices whose first columns are the coefficients of the entries of MX and MY
        coordMatrix := (Z,MZ) -> (C := sub(last coefficients(matrix{flatten entries MZ},Monomials=>gens ring ambient Z),K); C | random(K^(n+1),K^(n+1-(numColumns C))));
        (CX,CY) := (coordMatrix(X,MX),coordMatrix(Y,MY));
        if rank CX != n+1 or rank CY != n+1 then error "internal error encountered: unable to complete the coordinates";
        -- the isomorphism x -> z with MY(z) = MX(x), that is z * CY = x * CX
        return verify multirationalMap legacyRationalMap(ring ambient X,ring ambient Y,(vars ring ambient X) * CX * inverse CY);
    );
    pX := parametrize X;
    pY := parametrize Y;
    I := findIsomorphism(baseLocus pX,baseLocus pY,Verify=>false);
    M := solve(transpose coefficients first factor pX,transpose coefficients first factor (I*pY));
    verify multirationalMap legacyRationalMap(ring ambient X,ring ambient Y,(vars ring ambient X) * M)
);

EmbeddedProjectiveVariety ===> EmbeddedProjectiveVariety := (X,Y) -> findIsomorphism(X,Y,Verify=>true);

EmbeddedProjectiveVariety <=== EmbeddedProjectiveVariety := (X,Y) -> findIsomorphism(Y,X,Verify=>true);

ambientVariety = method(TypicalValue => MultiprojectiveVariety);
ambientVariety MultiprojectiveVariety := X -> if X#?"ambientVariety" then X#"ambientVariety" else ambient X;

isSubvariety = method(TypicalValue => Boolean);
isSubvariety MultiprojectiveVariety := X -> codim ambientVariety X > 0;

idealOfSubvariety = X -> (
    if not isSubvariety X then return ideal X;
    Y := ambientVariety X;
    if X.cache#?("idealOfSubvariety",Y) then return X.cache#("idealOfSubvariety",Y);
    X.cache#("idealOfSubvariety",Y) = trim sub(ideal X,ring Y)
);

makeSubvariety = method(TypicalValue => MultiprojectiveVariety, Options => {Verify => false});
makeSubvariety (MultiprojectiveVariety,MultiprojectiveVariety) := o -> (X,Y) -> (
    if ring ideal X =!= ring ideal Y then error "expected varieties in the same ambient multi-projective space";
    if o.Verify then if not isSubset(X,Y) then error "the first variety must be a subvariety of the second one";
    X#"ambientVariety" = Y;
    return X;
);
makeSubvariety Ideal := o -> I -> (
    Y := projectiveVariety(ring I,MinimalGenerators=>false,Saturate=>false);
    if # shape Y == 1 and dim Y >= 4 and codim Y > 0 and isGrass Y then Y = GG Y;
    X := projectiveVariety(lift(I,ambient ring I),MinimalGenerators=>true,Saturate=>false);
    (ideal X).cache#("isSubsetAsVarietyOf",ideal Y) = true;
    makeSubvariety(X,Y,Verify=>o.Verify)
);
makeSubvariety RingElement := o -> F -> makeSubvariety(ideal F,Verify=>o.Verify);
makeSubvariety (MultiprojectiveVariety,List) := o -> (X,L) -> makeSubvariety(X,if same apply(L,ambientVariety) then ambientVariety first L else ambient X,Verify=>o.Verify);
MultiprojectiveVariety % MultiprojectiveVariety := (X,Y) -> makeSubvariety(X,Y,Verify=>true);
projectiveVariety Matrix := o -> M -> makeSubvariety(ideal M,Verify=>false);
projectiveVariety RingElement := o -> f -> makeSubvariety(f,Verify=>false);

tangentialChowForm (EmbeddedProjectiveVariety,ZZ,ZZ) := o -> (X,s,l) -> (
    S := o.SingularLocus;
    if instance(S,EmbeddedProjectiveVariety) then S = ideal S;
    if S === null and X.cache#?"singularLocus" then S = ideal singularLocus X;
    W := makeSubvariety tangentialChowForm(ideal X,s,l,Variable=>(ring ambient X),Duality=>o.Duality,AffineChartGrass=>o.AffineChartGrass,AssumeOrdinary=>o.AssumeOrdinary,AffineChartProj=>o.AffineChartProj,SingularLocus=>S);
    try return makeSubvariety(W,GG(l,ambient X),Verify=>true) else error "something went wrong with the ambient Grassmannian of the tangential Chow Form";
);
tangentialChowForm (EmbeddedProjectiveVariety,ZZ) := o -> (X,s) -> tangentialChowForm(X,s,codim X -1 + s,Variable=>o.Variable,Duality=>o.Duality,AffineChartGrass=>o.AffineChartGrass,AssumeOrdinary=>o.AssumeOrdinary,AffineChartProj=>o.AffineChartProj,SingularLocus=>o.SingularLocus);
chowForm EmbeddedProjectiveVariety := o -> X -> tangentialChowForm(X,0,Variable=>o.Variable,Duality=>o.Duality,AffineChartGrass=>o.AffineChartGrass,AffineChartProj=>o.AffineChartProj);

Fano (ZZ,EmbeddedProjectiveVariety,Option) := (k,X,opt) -> (
    o := toList opt;
    if not(#o == 2 and first o === AffineChartGrass) then error "AffineChartGrass is the only available option for Fano(ZZ,EmbeddedProjectiveVariety)";
    if k <= -1 then error "expected a nonnegative integer";
    F := makeSubvariety fanoVariety(ideal X,k,AffineChartGrass=>last o);
    try return makeSubvariety(F,GG(k,ambient X),Verify=>true) else error "something went wrong with the ambient Grassmannian of the Fano variety";
);
Fano (ZZ,EmbeddedProjectiveVariety) := (k,X) -> Fano(k,X,AffineChartGrass=>true);
Fano (EmbeddedProjectiveVariety,Option) := (X,opt) -> (
    o := toList opt;
    if not(#o == 2 and first o === AffineChartGrass) then error "AffineChartGrass is the only available option for Fano(EmbeddedProjectiveVariety)";
    if instance(ambientVariety X,GrassmannianVariety) then (
        I := varietySweptOutByLinearSpaces(idealOfSubvariety X,AffineChartGrass=>last o);
        return projectiveVariety(sub(I,vars ring (ambientVariety X)#"ProjectiveSpace"),MinimalGenerators=>true,Saturate=>false);
    );
    if unique flatten apply(degrees X,first) == {1} then (
        F := makeSubvariety plucker(ideal X,AffineChartGrass=>last o);
        k := first Grass ring ambient F;
        try return makeSubvariety(F,GG(k,ambient X),Verify=>true) else error "something went wrong with the ambient Grassmannian";
    ) else return Fano(dim X,X,AffineChartGrass=>last o);
);
Fano EmbeddedProjectiveVariety := X -> Fano(X,AffineChartGrass=>true);


RationalMap = new Type of MutableHashTable;

globalAssignment RationalMap;

RationalMap.synonym = "rational map";

WeightedRationalMap = new Type of RationalMap; -- this isn't really a subtype

globalAssignment WeightedRationalMap;

WeightedRationalMap.synonym = "weighted-rational map";

netTexDescription RationalMap := o -> Phi -> (
    if o#"UseName" and hasAttribute(Phi,ReverseDictionary) then return (
        toString getAttribute(Phi,ReverseDictionary),
        texMath getAttribute(Phi,ReverseDictionary)
    );
    (netSource,texSource) := netTexDescription(source Phi,"UseName"=>o#"Short","Short"=>o#"Short");
    (netTarget,texTarget) := netTexDescription(target Phi,"UseName"=>o#"Short","Short"=>o#"Short");
    if o#"Short" then (
        if dim source Phi == -1 or dim target Phi == -1 then return (
            "map from " | netSource | " to " | netTarget,
            "\\text{map from }" | texSource | "\\text{ to }" | texTarget
        );
        if Phi#"baseLocus" =!= null and (Phi#"baseLocus")#"dimVariety" === -1 then (
            if Phi#"inverse" =!= null and (Phi#"inverse")#"baseLocus" =!= null and ((Phi#"inverse")#"baseLocus")#"dimVariety" === -1 then (
                if source Phi === target Phi and netSource == netTarget then return (
                    "automorphism of " | netSource,
                    "\\text{automorphism of }" | texSource
                );
                return (
                    "isomorphism from " | netSource | " to " | netTarget,
                    "\\text{isomorphism from }" | texSource | "\\text{ to }" | texTarget
                );
            );
            morType := if Phi#"isBirational" === true then "birational morphism" else if Phi#"isDominant" === true then "dominant morphism" else "morphism";
            return (
                morType | " from " | netSource | " to " | netTarget,
                "\\text{" | morType | " from }" | texSource | "\\text{ to }" | texTarget
            );
        );
        mapType := if Phi#"isBirational" === true then "birational map" else if Phi#"isDominant" === true then "dominant rational map" else "rational map";
        return (
            mapType | " from " | netSource | " to " | netTarget,
            "\\text{" | mapType | " from }" | texSource | "\\text{ to }" | texTarget
        );
    );
    netStr := "rational map between projective varieties";
    texStr := "\\begin{aligned}&\\text{rational map between projective varieties}";
    d := degreeOfDefiningForms Phi;
    if d =!= null then (
        n := #(factor Phi);
        if n == 1 then (
            netStr = netStr || ("represented by a tuple of homogeneous polynomials of degree " | (toString d));
            texStr = texStr | newline | "\\\\&\\text{represented by a tuple of homogeneous polynomials of degree }" | (texMath d);
        ) else (
            netStr = netStr || ("represented by " | (toString n) | " tuples of homogeneous polynomials of degrees " | (toString d));
            texStr = texStr | newline | "\\\\&\\text{represented by }" | (texMath n) | "\\text{ tuples of homogeneous polynomials of degrees }" | (texMath d);
        );
    );
    netStr = netStr || ("source variety: " | netSource) || ("target variety: " | netTarget);
    texStr = texStr | newline | "\\\\&\\text{source variety: }" | texSource | newline | "\\\\&\\text{target variety: }" | texTarget;
    if Phi#"baseLocus" =!= null then (
        (netBL,texBL) := netTexDescription baseLocus Phi;
        netStr = netStr || ("base locus: " | netBL);
        texStr = texStr | newline | "\\\\&\\text{base locus: }" | texBL;
    );
    if Phi#"isDominant" =!= null then (
        netStr = netStr || ("dominance: " | (toString Phi#"isDominant"));
        texStr = texStr | newline | "\\\\&\\text{dominance: }" | (texMath Phi#"isDominant");
    );
    if Phi#"isDominant" =!= true and Phi#"image" =!= null then (
        (netImage,texImage) := netTexDescription image Phi;
        netStr = netStr || ("image: " | netImage);
        texStr = texStr | newline | "\\\\&\\text{image: }" | texImage;
    );
    if Phi#"multidegree" =!= null then (
        netStr = netStr || ("multidegree: " | (toString multidegree Phi));
        texStr = texStr | newline | "\\\\&\\text{multidegree: }" | (texMath multidegree Phi);
    );
    if (Phi#"multidegree" =!= null and Phi#"image" =!= null) or Phi#"isBirational" === true then (
        netStr = netStr || ("degree: " | (toString degree Phi));
        texStr = texStr | newline | "\\\\&\\text{degree: }" | (texMath degree Phi);
    );
    (netStr,texStr | "\\end{aligned}")
);

? RationalMap := Phi -> (
    (n,t) := netTexDescription Phi;
    netTexMath(net n,t)
);

net RationalMap := Phi -> if hasAttribute(Phi,ReverseDictionary) then toString getAttribute(Phi,ReverseDictionary) else net(? Phi);
texMath RationalMap := Phi -> if hasAttribute(Phi,ReverseDictionary) then texMath getAttribute(Phi,ReverseDictionary) else texMath(? Phi);

describe RationalMap := Phi -> (
    baseLocus Phi;
    image Phi;
    if not instance(Phi,WeightedRationalMap) then (
        multidegree Phi;
        degree Phi;
    );
    (n,t) := netTexDescription Phi;
    netDescr := net n;
    texDescr := replace(///\\end\{aligned\}\z///,"",t);
    if not instance(Phi,WeightedRationalMap) then (
        N := # factor Phi;
        for i to N-1 do (
            ds := degreeSequence (factor Phi)_i;
            netDescr = netDescr || ("degree sequence (map " | toString(i+1) | "/" | toString(N) | "): " | (toString ds));
            texDescr = texDescr | newline | "\\\\&\\text{degree sequence (map " | toString(i+1) | "/" | toString(N) | "): }" | (texMath ds);
        );
    );
    netDescr = netDescr || ("coefficient ring: " | (toString coefficientRing Phi));
    texDescr = texDescr | newline | "\\\\&\\text{coefficient ring: }" | (texMath coefficientRing Phi);
    netTexMath(netDescr,texDescr | "\\end{aligned}")
);

expression RationalMap := Phi -> expression first netTexDescription(Phi,"Short"=>true); -- backward compatibility
shortTeX RationalMap := Phi -> shortTeX last netTexDescription(Phi,"Short"=>true);

RationalMap#{Standard,AfterPrint} = RationalMap#{Standard,AfterNoPrint} = Phi -> (
    << endl << concatenate(interpreterDepth:"o") << lineNumber << " : " << class Phi << " (" << first netTexDescription(Phi,"Short"=>true) << ")" << endl;
);
RationalMap#{WebApp,AfterPrint} = RationalMap#{WebApp,AfterNoPrint} = Phi -> customWebAppAfterPrint(class Phi, " (", shortTeX Phi, ")");

toString RationalMap := Phi -> "rationalMap("|(toString apply(factor Phi,f -> toString super f))|","|(toString target Phi)|")"; -- this doesn't work well

multirationalMap = method(TypicalValue => RationalMap);

multirationalMap (List,MultiprojectiveVariety) := (L,Y) -> (
    if not (# L > 0 and all(L,f -> instance(f,LegacyRationalMap) or instance(f,LegacyMultihomogeneousRationalMap))) then error "expected a nonempty list of LegacyRationalMap or LegacyMultihomogeneousRationalMap objects";
    R := unique apply(L,source);
    if #R != 1 then error "expected a list of rational maps from the same source variety";
    R = first R;
    K := coefficientRing ambient R;
    if K =!= coefficientRing Y then error("expected a multi-projective variety defined over "|toString(K));
    m := apply(L,f -> if instance(f#"dimAmbientSource",ZZ) then f#"dimAmbientSource" else if instance(f#"dimAmbientSource",Sequence) then #(f#"dimAmbientSource")-1 else error "internal error encountered");
    if m =!= Y#"dimAmbientSpaces"
    then if # m == 1
         then error("expected a subvariety of PP^"|toString(first m))
         else error("expected a subvariety of a product of "|toString(# m)|" projective spaces of dimensions "|(toString toSequence m));
    Phi := new RationalMap from {
        symbol cache => new CacheTable,
        "maps" => L,
        "target" => Y,
        "source" => projectiveVariety(R,Saturate=>false),
        "image" => null,
        "isDominant" => null,
        "isBirational" => null,
        "graph" => null,
        "multidegree" => null,
        "baseLocus" => null,
        "inverse" => null
    };
    if instance(Phi#"source",WeightedProjectiveVariety) or instance(Phi#"target",WeightedProjectiveVariety) then Phi = new WeightedRationalMap from Phi;
    return Phi;
);

multirationalMap List := L -> (
    if not (# L > 0 and all(L,f -> instance(f,LegacyRationalMap) or instance(f,LegacyMultihomogeneousRationalMap))) then error "expected a nonempty list of LegacyRationalMap or LegacyMultihomogeneousRationalMap objects";
    Y := productVars apply(L,f -> projectiveVariety(target f,Saturate=>false));
    Phi := multirationalMap(L,Y);
    if #L == 1 then (
        if (map first L).cache#?"toMultirationalMapFromRationalMap" then Phi = (map first L).cache#"toMultirationalMapFromRationalMap" else (
            Phi.cache#"toRationalMapFromMultirationalMap" = first L;
            (map first L).cache#"toMultirationalMapFromRationalMap" = Phi;
        );
        Phi#"isDominant" = (first L)#"isDominant";
        Phi#"isBirational" = (first L)#"isBirational";
        if # (first L)#"projectiveDegrees" > 0 then Phi#"multidegree" = (first L)#"projectiveDegrees";
        if instance(first L,LegacyRationalMap) and (first L)#"inverseRationalMap" =!= null then (
            Phi#"inverse" = multirationalMap({(first L)#"inverseRationalMap"},source Phi);
            setSource(Y,Phi#"inverse");
            (Phi#"inverse")#"isDominant" = true;
            (Phi#"inverse")#"isBirational" = true;
            Phi#"isDominant" = true;
            Phi#"isBirational" = true;
            if # ((first L)#"inverseRationalMap")#"projectiveDegrees" > 0 then (Phi#"inverse")#"multidegree" = ((first L)#"inverseRationalMap")#"projectiveDegrees";
            (Phi#"inverse")#"inverse" = Phi;
        );
        if (first L)#"idealImage" =!= null and numgens (first L)#"idealImage" > 0 then (
            Phi#"image" = projectiveVariety(lift((first L)#"idealImage",ring ambient Y),MinimalGenerators=>true,Saturate=>false);
        );
    );
    Phi
);

rationalMap = method(TypicalValue => RationalMap, Options => {Dominant => null});

rationalMap (List,MultiprojectiveVariety) := o -> (L,Y) -> (
    if o.Dominant =!= null then error "option Dominant is not allowed when you specify the target";
    if all(L,l -> instance(l,RingMap) or instance(l,Matrix) or instance(l,Ideal) or (instance(l,List) and #l>0 and all(l,i -> instance(i,RingElement)))) then L = apply(L,l -> legacyRationalMap(l,Dominant=>"notSimplify"));
    return multirationalMap(L,Y);
);

rationalMap List := o -> L -> (
    if #L == 0 then error "expected a nonempty list";
    if all(L,l -> instance(l,RingElement)) then L = {L};
    if all(L,l -> instance(l,RingMap) or instance(l,Matrix) or instance(l,Ideal) or (instance(l,List) and #l>0 and all(l,i -> instance(i,RingElement)))) then L = apply(L,l -> legacyRationalMap(l,Dominant=>"notSimplify"));
    Phi := multirationalMap L;
    if o.Dominant === null then return Phi;
    if o.Dominant === true or o.Dominant === infinity then return multirationalMap(Phi,image Phi);
    if instance(o.Dominant,ZZ) then return multirationalMap(Phi,image(Phi,o.Dominant));
    if instance(o.Dominant,Ideal) then return check multirationalMap(Phi,projectiveVariety(o.Dominant));
    if instance(o.Dominant,MultiprojectiveVariety) then return check multirationalMap(Phi,o.Dominant);
    error "invalid value for option Dominant";
);

rationalMap RationalMap := o -> Phi -> (
    Psi := rationalMap(factor super Phi,Dominant=>o.Dominant);
    setSource(source Phi,Psi)
);

multirationalMap LegacyRationalMap := phi -> multirationalMap {phi};
multirationalMap LegacyMultihomogeneousRationalMap := phi -> multirationalMap {phi};
rationalMap LegacyRationalMap := rationalMap LegacyMultihomogeneousRationalMap := o -> phi -> rationalMap({phi},Dominant=>o.Dominant);

toLegacyRationalMap = method(TypicalValue => LegacyRationalMap);
toLegacyRationalMap (RationalMap,Boolean) := (Phi,withInverse) -> (
    if # factor Phi > 1 then error "expected a multi-rational map whose target is embedded in a single projective space";
    f := legacyRationalMap(toRingMap(Phi,ring target Phi),Dominant=>"notSimplify");
    if Phi.cache#?"toRationalMapFromMultirationalMap" then f = Phi.cache#"toRationalMapFromMultirationalMap" else (
        (map f).cache#"toMultirationalMapFromRationalMap" = Phi;
        Phi.cache#"toRationalMapFromMultirationalMap" = f;
    );
    if Phi#"isDominant" =!= null then setKeyValue(f,"isDominant",Phi#"isDominant");
    if Phi#"isBirational" =!= null then setKeyValue(f,"isBirational",Phi#"isBirational");
    if Phi#"multidegree" =!= null then setKeyValue(f,"projectiveDegrees",Phi#"multidegree");
    if (first factor Phi)#"maps" =!= null and f#"maps" === null then setKeyValue(f,"maps",apply(maps first factor Phi,m -> if source m === ring target Phi then m else map(target m,ring target Phi,toMatrix m)));
    if Phi#"image" =!= null and f#"idealImage" === null then forceImage(f,sub(ideal image Phi,ring target Phi));
    if withInverse and Phi#"inverse" =!= null and instance(f,LegacyRationalMap) and f#"inverseRationalMap" === null then (
        g := toLegacyRationalMap(inverse Phi,false);
        if g#"inverseRationalMap" === null then forceInverseMap(f,g);
    );
    return f;
);
toLegacyRationalMap RationalMap := Phi -> toLegacyRationalMap(Phi,true);

matrix RationalMap := o -> Phi -> (
    if # factor Phi > 1 then error "expected a multi-rational map whose target is embedded in a single projective space";
    matrix first factor Phi
);

entries RationalMap := Phi -> apply(factor Phi,entries);

multirationalMap (RationalMap,MultiprojectiveVariety) := (Phi,Y) -> (
    if Y === target Phi then return Phi;
    L := factor Phi;
    if Y === ambient target Phi then L = apply(L,super);
    Psi := multirationalMap(L,Y);
    setSource(source Phi,Psi);
    Psi#"image" = Phi#"image";
    if Psi#"image" === Y then Psi#"isDominant" = true;
    -- if Phi.cache#?"compositionWithSegreEmbedding" then Psi.cache#"compositionWithSegreEmbedding" = Phi.cache#"compositionWithSegreEmbedding";  -- do not copy: depends on the target
    if Phi#"graph" =!= null then Psi#"graph" = (first graph Phi, multirationalMap(last graph Phi,Y));
    Psi#"multidegree" = Phi#"multidegree";
    Psi#"baseLocus" = Phi#"baseLocus";
    return Psi;
);
rationalMap (RationalMap,MultiprojectiveVariety) := o -> (Phi,Y) -> multirationalMap(Phi,Y);

strongCheck = method();
strongCheck RationalMap := Phi -> (
    if not isMultisaturated ideal source Phi then error "the ideal of the source is not multi-saturated";
    if not isMultisaturated ideal target Phi then error "the ideal of the target is not multi-saturated";
    check Phi
);

isWellDefined RationalMap := (cacheValue "isWellDefined") (Phi -> (
    if target Phi === ambient target Phi then return true;
    f := toRingMap(Phi,ring ambient target Phi);
    f(ideal target Phi) == 0
));

check RationalMap := o -> Phi -> if isWellDefined Phi then return Phi else error "the target variety is not compatible with the maps";

checkRepresentatives = method();
checkRepresentatives RationalMap := Phi -> (
    local F;
    for phi in factor Phi do (
        F = phi#"maps";
        if F =!= null then for i from 1 to #F - 1 do if minors(2,(toMatrix F_i)||(toMatrix F_0)) != 0 then error "found two representatives that do not define the same map";
    );
);

checkAndCompare = method();
checkAndCompare (RationalMap,Boolean) := (Phi,recursive) -> (
    try (checkRepresentatives Phi; strongCheck Phi) else error "found a wrong map";
    if Phi#"image" =!= null then (if not isMultisaturated ideal image Phi then error "found a wrong ideal for an image");
    if Phi#"inverse" =!= null and recursive then (
        if Phi * Phi^-1 != 1 then error "found a wrong inverse map";
        if Phi#"isDominant" === false or Phi#"isBirational" === false or (inverse Phi)#"isDominant" === false or (inverse Phi)#"isBirational" === false then error "found wrong value for 'isDominant' or 'isBirational'";
        if Phi#"multidegree" =!= null and (inverse Phi)#"multidegree" =!= null then if multidegree inverse Phi != reverse multidegree Phi then error "found a wrong multidegree";
        checkAndCompare(inverse Phi,false));
    if Phi#"graph" =!= null then (
        checkAndCompare(first graph Phi,true);
        checkAndCompare(last graph Phi,true);
        if (first graph Phi) * Phi != last graph Phi then error "found a wrong graph");
);
checkAndCompare (RationalMap,RationalMap) := (Phi,Psi) -> (
    checkAndCompare(Phi,true);
    checkAndCompare(Psi,true);
    if Phi != Psi then return false;
    if Phi#"image" =!= null and Psi#"image" =!= null then (if image Phi != image Psi then error "found wrong value for 'image'");
    if Phi#"baseLocus" =!= null and Psi#"baseLocus" =!= null then (if baseLocus Phi != baseLocus Psi then error "found wrong value for 'baseLocus'");
    if Phi#"multidegree" =!= null and Psi#"multidegree" =!= null then (if multidegree Phi != multidegree Psi then error "found wrong value for 'multidegree'");
    if Phi#"isDominant" =!= null and Psi#"isDominant" =!= null then (if Phi#"isDominant" != Psi#"isDominant" then error "found wrong value for 'isDominant'");
    if Phi#"isBirational" =!= null and Psi#"isBirational" =!= null then (if Phi#"isBirational" != Psi#"isBirational" then error "found wrong value for 'isBirational'");
    if Phi#"graph" =!= null and Psi#"graph" =!= null then (if source graph Phi != source graph Psi then error "found wrong value for 'graph'");
    return true;
);
RationalMap <==> RationalMap := (Phi,Psi) -> checkAndCompare(Phi,Psi);

source RationalMap := Phi -> Phi#"source";

target RationalMap := Phi -> Phi#"target";

coefficientRing RationalMap := Phi -> coefficientRing target Phi;

factor RationalMap := o -> Phi -> Phi#"maps";

projectionMaps RationalMap := (cacheValue "projection maps") (Phi -> apply(projections target Phi,f -> Phi * f));

toRingMap = method();
toRingMap (RationalMap,Ring) := (Phi,R) -> (
    F := factor Phi;
    if #F == 1 then if R === target first F then return map first F;
    M := matrix first F;
    for i from 1 to #F-1 do M = M | (matrix F_i);
    map(ring source Phi,R,M)
);

segre RationalMap := (cacheValue "compositionWithSegreEmbedding") (Phi -> (
    s := segre target Phi;
    f := toRingMap(Phi,source s);
    legacyRationalMap(f * (map s),Dominant=>"notSimplify")
));

compose (RationalMap,RationalMap) := RationalMap => {} >> o -> (Phi,Psi) -> (
    if Phi.cache#?("composition",Psi) then return Phi.cache#("composition",Psi);
    if ring ambient target Phi === ring ambient source Psi and target Phi == source Psi then (
        f := toRingMap(Phi,ring source Psi);
        Eta := multirationalMap(apply(factor Psi,g -> legacyRationalMap(compose(f,map g),Dominant=>"notSimplify")),target Psi);
        setSource(source Phi,Eta);
        if Phi#"isDominant" === true and Psi#"isDominant" === true then Eta#"isDominant" = true;
        if Phi#"isBirational" === true and Psi#"isBirational" === true then Eta#"isBirational" = true;
        return Phi.cache#("composition",Psi) = Eta;
    );
    try Phi' := check multirationalMap(super Phi,source Psi) else error "multi-rational maps not composable: not able to define a natural map from the target of the first one to the source of the second one";
    Phi.cache#("composition",Psi) = compose(Phi',Psi)
);

RationalMap * RationalMap := (Phi,Psi) -> compose(Phi,Psi);

RationalMap * LegacyMultihomogeneousRationalMap := (Phi,Psi) -> compose(Phi,multirationalMap {Psi});
RationalMap * LegacyRationalMap := (Phi,Psi) -> compose(Phi,multirationalMap {Psi});
LegacyMultihomogeneousRationalMap * RationalMap := (Phi,Psi) -> compose(multirationalMap {Phi},Psi);
LegacyRationalMap * RationalMap := (Phi,Psi) -> compose(multirationalMap {Phi},Psi);

RationalMap == RationalMap := (Phi,Psi) -> (
    if Phi === Psi then return true;
    if ring ideal source Phi =!= ring ideal source Psi or source Phi != source Psi then error "expected multi-rational maps with the same source";
    if ring ideal target Phi =!= ring ideal target Psi or target Phi != target Psi then error "expected multi-rational maps with the same target";
    F := factor Phi;
    G := factor Psi;
    if #F != #G then error "internal error encountered: different numbers of factors";
    if instance(target Phi,WeightedProjectiveVariety) then error "not implemented yet: equality of (multi-)rational maps with target a weighted-projective variety";
    for i to #F-1 do if minors(2,(matrix F_i)||(matrix G_i)) != 0 then return false;
    return true;
);

RationalMap == LegacyMultihomogeneousRationalMap := (Phi,Psi) -> Phi == multirationalMap {Psi};
RationalMap == LegacyRationalMap := (Phi,Psi) -> Phi == multirationalMap {Psi};
LegacyMultihomogeneousRationalMap == RationalMap := (Phi,Psi) -> multirationalMap {Phi} == Psi;
LegacyRationalMap == RationalMap := (Phi,Psi) -> multirationalMap {Phi} == Psi;

ZZ _ MultiprojectiveVariety := (n,X) -> (
    if n == 0 then (
        if not X.cache#?"emptySubscheme" then (
            O := projectiveVariety(ideal(1_(ring ambient X)),MinimalGenerators=>true,Saturate=>false);
            O#"dimVariety" = -1;
            X.cache#"emptySubscheme" = O;
        );
        return X.cache#"emptySubscheme";
    );
    if n =!= 1 then error "expected integer to be 0 or 1";
    I := multirationalMap(projections X,X);
    setSource(X,I);
    I#"isDominant" = true;
    I#"isBirational" = true;
    I#"baseLocus" = 0_X;
    I#"inverse" = I;
    I
);

random RationalMap := o -> Phi -> (
    S := ambient source Phi;
    f := rationalMap(apply(entries diagonalMatrix toList(# shape S : 1),shape S,(d,i) -> apply(i+1,j -> random(d,ring S))),S);
    -- assert(isIsomorphism f);
    T := ambient target Phi;
    g := rationalMap(apply(entries diagonalMatrix toList(# shape T : 1),shape T,(d,i) -> apply(i+1,j -> random(d,ring T))),T);
    -- assert(isIsomorphism g);
    (f||(source Phi)) * Phi * rationalMap(g|target Phi,Dominant=>true)
);

multirationalMap (MultiprojectiveVariety,MultiprojectiveVariety,Boolean) := (X,Y,b) -> ( --undocumented
    if X === Y then return 1_X;
    I := multirationalMap(1_X,Y);
    if b then (try return check I else error "not able to define a natural map between the two varieties") else return I;
);
multirationalMap (MultiprojectiveVariety,MultiprojectiveVariety) := (X,Y) -> multirationalMap(X,Y,true);
rationalMap (MultiprojectiveVariety,MultiprojectiveVariety) := o -> (X,Y) -> multirationalMap(X,Y);

RationalMap == ZZ := (Phi,n) -> (
    if n =!= 1 then error "encountered integer other than 1 in comparison with a multi-rational map";
    if ring ideal source Phi =!= ring ideal target Phi or source Phi != target Phi then error "source and target are different";
    Phi == 1_(source Phi)
);
ZZ == RationalMap := (n,Phi) -> Phi == n;

RationalMap ^ ZZ := (Phi,j) -> (
   if j == 0 then if ring ideal source Phi === ring ideal target Phi and source Phi == target Phi then return 1_(source Phi) else error "expected non-zero integer";
   if j < 0 then (Psi := inverse Phi; return (Psi^(-j)));
   Psi2 := Phi; for i from 1 to j-1 do Psi2 = Psi2 * Phi;
   return Psi2;
);

RationalMap MultiprojectiveVariety := (Phi,Z) -> (
    if Phi.cache#?("directImage",Z) then return Phi.cache#("directImage",Z);
    if ring ambient source Phi =!= ring ambient Z then error "expected a multi-projective variety in the same ambient multi-projective space of the source of the map";
    if not isSubset(Z,source Phi) then error "expected a subvariety of the source of the map";
    F := apply(factor Phi,f -> lift(matrix f,ring ambient source Phi));
    s := # F;
    n := apply((source Phi)#"dimAmbientSpaces",i->i+1);
    m := apply((target Phi)#"dimAmbientSpaces",i->i+1);
    K := coefficientRing Phi;
    t := local t;
    R := K[t_0 .. t_(s-1), flatten gensRing(K,n|m), MonomialOrder => Eliminate (s + sum n)];
    subx := map(R,ring ambient source Phi,submatrix(vars R,{s .. s + sum n - 1}));
    suby := map(R,ring ambient target Phi,submatrix(vars R,{s + sum n .. s + sum n + sum m - 1}));
    suby' := map(ring ambient target Phi,R,matrix{toList(s + sum n : 0)} | vars ring ambient target Phi);
    yy := (target Phi)#"multigens";
    I := subx(ideal Z) + sum(s,i -> ideal(suby(matrix{yy_i}) - t_i * subx(F_i)));
    if instance(target Phi,WeightedProjectiveVariety) then (
        d := flatten degrees ring ideal target Phi;
        y := flatten entries suby(matrix{yy_0});
        f := flatten entries subx(F_0);
        if not(# yy == 1 and # F == 1 and # m == 1 and # d == m_0 and # y == m_0 and # f == m_0) then error "internal error encountered";
        I = subx(ideal Z) + ideal(for i to #d-1 list (y#i - t#0^(d#i) * f#i));
    );
    Phi.cache#("directImage",Z) = projectiveVariety(suby' ideal selectInSubring(1,gens gb I),MinimalGenerators=>true,Saturate=>false)
);

imageViaGradedKernel = Phi -> (
    if not(# factor Phi == 1 and degreeLength ring ambient source Phi == 1 and degreeLength ring ambient target Phi == 1) then return;
    d := degreeOfDefiningForms Phi;
    if not(instance(d,ZZ) and d > 0) then return;
    g := map(ring source Phi,ring ambient target Phi,matrix Phi,DegreeMap => (a -> d * a));
    if not isHomogeneous g then return;
    projectiveVariety(kernel g,MinimalGenerators=>true,Saturate=>false)
);

image RationalMap := Phi -> (
    if Phi#"image" =!= null then return Phi#"image";
    if Phi#"isDominant" === true then return target Phi;
    Y := imageViaGradedKernel Phi;
    Phi#"image" = if Y =!= null then Y else Phi (source Phi);
    Phi#"isDominant" = isSubset(target Phi,Phi#"image");
    if Phi#"isDominant" then Phi#"image" = target Phi;
    return Phi#"image";
);

LegacyRationalMap MultiprojectiveVariety := (Phi,X) -> (multirationalMap Phi) X;
LegacyMultihomogeneousRationalMap MultiprojectiveVariety := (Phi,X) -> (multirationalMap Phi) X;

directImageStrongInt (MutableHashTable,MultiprojectiveVariety) := (Phi,X) -> (
    if not (instance(Phi,LegacyRationalMap) or instance(Phi,LegacyMultihomogeneousRationalMap)) then error "internal error encountered: expected a legacy rational map";
    if ambient source Phi =!= ring ideal X then error "expected a multi-projective variety in the same ambient multi-projective space of the source of the map";
    makeSubvariety directImageStrongInt(Phi,ideal X)
);

image (RationalMap,ZZ) := (Phi,d) -> projectiveVariety(image(toLegacyRationalMap super Phi,d),MinimalGenerators=>false,Saturate=>false);
image (ZZ,RationalMap) := (d,Phi) -> projectiveVariety(image(d,toLegacyRationalMap super Phi),MinimalGenerators=>false,Saturate=>false);

image (RationalMap,String) := (Phi,alg) -> (
    if Phi#"image" =!= null then return Phi#"image";
    if Phi#"isDominant" === true then return target Phi;
    Y := projectiveVariety(image(toLegacyRationalMap super Phi,alg),MinimalGenerators=>false,Saturate=>false);
    if Phi#"image" === null then Phi#"image" = Y;
    Phi#"isDominant" = isSubset(target Phi,Phi#"image");
    if Phi#"isDominant" then Phi#"image" = target Phi;
    return Phi#"image";
);

-- consider implementing image(LegacyMultihomogeneousRationalMap,String) in Cremona.m2
image (WeightedRationalMap,String) := (Phi,alg) -> (
    -- if alg =!= "F4" and alg =!= "MGB" then error "expected Strategy to be \"F4\" or \"MGB\"";
    if Phi#"image" =!= null then return Phi#"image";
    if Phi#"isDominant" === true then return target Phi;
    n := dim ambient source Phi;
    m := dim ambient target Phi;
    K := coefficientRing Phi;
    t := local t; x := local x;
    R := K[t_0..t_n, x_0..x_m, MonomialOrder=>Eliminate(n+1)];
    s := map(R,ring ambient source Phi,{t_0..t_n});
    F := s lift(matrix Phi,ring ambient source Phi);
    I := s ideal source Phi;
    s' := map(R,ring ambient target Phi,{x_0..x_m});
    J := s' ideal target Phi;
    V := I + J + ideal(F - matrix{{x_0..x_m}});
    G := groebnerBasis(V,Strategy=>alg);
    G' := ideal sub(selectInSubring(1,G),K[x_0..x_m]);
    Phi#"image" = projectiveVariety(sub(G',vars ring ambient target Phi),MinimalGenerators=>true,Saturate=>false);
    Phi#"isDominant" = isSubset(target Phi,Phi#"image");
    if Phi#"isDominant" then Phi#"image" = target Phi;
    Phi#"image"
);

forceImage (RationalMap,MultiprojectiveVariety) := (Phi,X) -> (
    if ring ideal X =!= ring ideal target Phi then error "expected a subvariety of the target of the map";
    if Phi#"image" =!= null then error "not permitted to reassign image of rational map";
    J := if X === target Phi then null else sub(ideal X,ring target Phi);
    isWholeTarget := J === null or gens J == 0;
    if isWholeTarget then (
        if Phi#"isDominant" === false then error "cannot force a nondominant map to be dominant";
        Phi#"isDominant" = true;
        if # shape X > 1 then return;
    );
    if # shape X > 1 then error "not implemented yet: forceImage for rational maps with target a multi-projective variety";
    f := toLegacyRationalMap Phi;
    if multirationalMap f =!= Phi then error "internal error: inconsistent LegacyRationalMap-to-RationalMap cache";
    if isWholeTarget then return;
    if target f =!= ring target Phi then error "internal error encountered: unexpected target of the legacy rational map";
    if f#"idealImage" === null then forceImage(f,J);
    multirationalMap f;
    if Phi#"image" === null then error "internal error: image not propagated from LegacyRationalMap to RationalMap";
    if Phi#"image" != X then error "internal error: propagated image does not match the assigned image";
    Phi#"image" = X;
);
forceImage (RationalMap,ZZ) := (Phi,d) -> forceImage(Phi,image(Phi,d));

inverseImageViaMultirationalMapWeak = (Phi,Z) -> (
    if Phi.cache#?("inverseImage",Z) then return Phi.cache#("inverseImage",Z);
    if ring ambient target Phi =!= ring ambient Z then error "expected a multi-projective variety in the same ambient multi-projective space of the target of the map";
    -- if not isSubset(Z,target Phi) then error "expected a subvariety of the target of the map";
    F := apply(factor Phi,f -> ideal matrix f);
    g := toRingMap(Phi,ring target Phi);
    I := g sub(ideal Z,ring target Phi);
    K := coefficientRing Phi;
    if K === ZZ/(char K) and char K > 1000 then F = apply(F,f -> ideal sum(for i to numgens f -1 list random K, f_*, (u,v) -> u*v));
    for f in F do I = saturate(I,f);
    Phi.cache#("inverseImage",Z) = makeSubvariety multisaturate I
);

RationalMap ^* := (Phi) -> MultiprojectiveVariety := (Z) -> inverseImageViaMultirationalMapWeak(Phi,Z);

RationalMap ^^ MultiprojectiveVariety := (Phi,Z) -> (
    -- A fast inverse image but to be used only when Phi is a linear embedding (intended for internal use only)
    if Phi.cache#?("inverseImage",Z) then return Phi.cache#("inverseImage",Z);
    if ring ambient target Phi =!= ring ambient Z then error "expected a projective variety in the same ambient projective space of the target of the map";
    if not(#(shape source Phi) == 1 and #(shape target Phi) == 1 and codim source Phi == 0 and degreeOfDefiningForms Phi === 1) then error "expected a linear morphism between projective spaces";
    g := toRingMap(Phi,ring target Phi);
    Phi.cache#("inverseImage",Z) = projectiveVariety(g sub(ideal Z,ring target Phi),MinimalGenerators=>true,Saturate=>false)
);

RationalMap ^** MultiprojectiveVariety := (Phi,Z) -> (
    if ring ambient target Phi =!= ring ambient Z then error "expected a multi-projective variety in the same ambient multi-projective space of the target of the map";
    -- if not isSubset(Z,target Phi) then error "expected a subvariety of the target of the map";
    -- <<"--warning: the code for ^** must be improved, use instead the method ^*"<<endl;
    makeSubvariety multisaturate ((segre Phi)^** ((segre target Phi) ideal Z))
);

inverseImageWeakInt (MutableHashTable,EmbeddedProjectiveVariety) := (Phi,X) -> (
    if not (instance(Phi,LegacyRationalMap) or instance(Phi,LegacyMultihomogeneousRationalMap)) then error "internal error encountered: expected a legacy rational map";
    if ambient target Phi =!= ring ideal X then error "expected a variety in the same ambient space of the target of the map";
    makeSubvariety inverseImageWeakInt(Phi,ideal X)
);

inverseImageStrongInt (MutableHashTable,EmbeddedProjectiveVariety) := (Phi,X) -> (
    if not (instance(Phi,LegacyRationalMap) or instance(Phi,LegacyMultihomogeneousRationalMap)) then error "internal error encountered: expected a legacy rational map";
    if ambient target Phi =!= ring ideal X then error "expected a variety in the same ambient space of the target of the map";
    makeSubvariety inverseImageStrongInt(Phi,ideal X)
);
LegacyRationalMap ^** EmbeddedProjectiveVariety := (Phi,X) -> inverseImageStrongInt(Phi,X);
LegacyMultihomogeneousRationalMap ^** EmbeddedProjectiveVariety := (Phi,X) -> inverseImageStrongInt(Phi,X);

graphViaElim = Phi -> (
    n := apply((source Phi)#"dimAmbientSpaces",i->i+1);
    m := apply((target Phi)#"dimAmbientSpaces",i->i+1);
    s := #m;
    K := coefficientRing Phi;
    R' := ring first first gensRing(K,n|m);
    t := local t;
    R := K[t_0 .. t_(s-1), gens R', MonomialOrder => Eliminate s];
    subx := map(R,ring ambient source Phi,submatrix(vars R,{s .. s + sum n - 1}));
    suby := map(R,ring ambient target Phi,submatrix(vars R,{s + sum n .. s + sum n + sum m - 1}));
    yy := apply((target Phi)#"multigens",y -> suby matrix{y});
    F := apply(factor Phi,f -> subx lift(matrix f,ring ambient source Phi));
    I := subx(ideal source Phi) + sum(s,i -> ideal(yy_i - t_i * F_i));
    projectiveVariety(quotient trim sub(ideal selectInSubring(1,gens gb I),R'),MinimalGenerators=>false,Saturate=>false)
);

SymmIdeal = Phi -> (
    n := apply((source Phi)#"dimAmbientSpaces",i->i+1);
    r := #n;
    m := apply((target Phi)#"dimAmbientSpaces",i->i+1);
    s := #m;
    K := coefficientRing Phi;
    g := gensRing(K,n|m);
    R := ring first first g;
    subx := map(R,ring ambient source Phi,submatrix(vars R,{0 .. sum n - 1}));
    suby := map(R,ring ambient target Phi,submatrix(vars R,{sum n .. sum n + sum m - 1}));
    yy := apply((target Phi)#"multigens",y -> suby matrix{y});
    F := apply(factor Phi,f -> subx lift(syz matrix f,ring ambient source Phi));
    I := subx(ideal source Phi) + sum(s,i -> ideal(yy_i * F_i));
    -- for i to r-1 do I = saturate(I,ideal g_i);
    trim I -- this may not be multi-saturated
);

graphViaSyzygies = Phi -> (
    I := SymmIdeal Phi;
    n := apply((source Phi)#"dimAmbientSpaces",i->i+1);
    subx := map(ring I,ring ambient source Phi,submatrix(vars ring I,{0 .. sum n - 1}));
    F := apply(factor Phi,f -> subx lift(first flatten entries compress matrix f,ring ambient source Phi));
    for i to #F-1 do I = saturate(I,F_i);
    projectiveVariety(quotient trim I,MinimalGenerators=>false,Saturate=>false)
);

graphViaKoszul = Phi -> (
    n := apply((source Phi)#"dimAmbientSpaces",i->i+1);
    m := apply((target Phi)#"dimAmbientSpaces",i->i+1);
    s := #m;
    K := coefficientRing Phi;
    R := ring first first gensRing(K,n|m);
    subx := map(R,ring ambient source Phi,submatrix(vars R,{0 .. sum n - 1}));
    suby := map(R,ring ambient target Phi,submatrix(vars R,{sum n .. sum n + sum m - 1}));
    yy := apply((target Phi)#"multigens",y -> suby matrix{y});
    F := apply(factor Phi,f -> subx lift(matrix f,ring ambient source Phi));
    I := subx(ideal source Phi) + sum(s,i -> minors(2,yy_i || F_i));
    for i to s-1 do I = saturate(I,ideal F_i);
    projectiveVariety(quotient trim I,MinimalGenerators=>false,Saturate=>false)
);

graph RationalMap := o -> Phi -> (
    if Phi#"graph" =!= null then return Phi#"graph";
    if instance(Phi,WeightedRationalMap) then error "not implemented yet: graph of a weighted-rational map";
    local G;
    if o.BlowUpStrategy === "Eliminate" then G = graphViaElim(Phi) else (
        if o.BlowUpStrategy === "Syzygies" or o.BlowUpStrategy === "Saturate" then G = graphViaSyzygies(Phi) else (
            if o.BlowUpStrategy === "Koszul" then G = graphViaKoszul(Phi) else (
                error "possible values for the option BlowUpStrategy are: \"Eliminate\", \"Syzygies\", \"Koszul\"";
            );
        );
    );
    r := # (source Phi)#"dimAmbientSpaces";
    s := # (target Phi)#"dimAmbientSpaces";
    pr := projections G;
    psi1 := multirationalMap(take(pr,r),source Phi);
    psi2 := multirationalMap(take(pr,-s),target Phi);
    psi1#"isDominant" = true;
    psi1#"isBirational" = true;
    psi2#"isDominant" = Phi#"isDominant";
    psi2#"isBirational" = Phi#"isBirational";
    Phi#"graph" = (psi1,psi2)
);

reverseGraph = method();
reverseGraph (RationalMap,RationalMap) := (p1,p2) -> (
    G := source(p1,p2);
    n := apply((target p1)#"dimAmbientSpaces",i -> i+1);
    m := apply((target p2)#"dimAmbientSpaces",i -> i+1);
    R := ring first first gensRing(coefficientRing G,m|n);
    s := map(R,ring ideal G,submatrix(vars R,{sum m .. sum m + sum n - 1}) | submatrix(vars R,{0 .. sum m - 1}));
    G' := projectiveVariety(quotient trim s ideal G,MinimalGenerators=>false,Saturate=>false);
    p1' := multirationalMap(take(projections G',# m),target p2);
    p2' := multirationalMap(take(projections G',-(# n)),target p1);
    p1'#"isDominant" = p2#"isDominant";
    p1'#"isBirational" = p2#"isBirational";
    p2'#"isDominant" = p1#"isDominant";
    p2'#"isBirational" = p1#"isBirational";
    (p1',p2')
);

multidegree RationalMap := Phi -> (
    if Phi#"multidegree" =!= null then return Phi#"multidegree";
    Phi#"multidegree" = multidegree graph Phi
);

multidegree (RationalMap,RationalMap) := (p1,p2) -> (
    P := multidegree source(p1,p2);
    n := (target p1)#"dimAmbientSpaces";
    m := (target p2)#"dimAmbientSpaces";
    k := (sum n) + (sum m) - first degree P;
    -- assert(k == dim source(p1,p2));
    N := product apply(#n,i -> n_i+1) -1;
    M := product apply(#m,i -> m_i+1) -1;
    T1 := take(gens ring P,#n);
    T2 := take(gens ring P,-(#m));
    mon := (product apply(#n,i -> T1_i^(n_i))) * (product apply(#m,i -> T2_i^(m_i)));
    d := local d;
    for i from 0 to max(0,k-M) -1 do d_i = 0;
    for i from max(0,k-M) to min(k,N) do d_i = coefficient(mon,P * (sum T1)^i * (sum T2)^(k-i));
    for i from min(k,N) + 1 to k do d_i = 0;
    reverse for i to k list d_i
);

source (RationalMap,RationalMap) := (p1,p2) -> (
    if source p1 =!= source p2 then error "expected the graph of a multi-rational map";
    n := (target p1)#"dimAmbientSpaces";
    m := (target p2)#"dimAmbientSpaces";
    if n|m != (source p1)#"dimAmbientSpaces" then error "expected the graph of a multi-rational map";
    source p1
);

degree RationalMap := Phi -> (
    if Phi#"isBirational" === true then return 1;
    d := lift((last multidegree Phi)/(degree image Phi),ZZ);
    if (Phi#"isDominant" === true and Phi#"isBirational" === false and d == 1) then error "internal error encountered: obtained an incoherent value for the degree";
    if d != 1 then Phi#"isBirational" = false;
    if Phi#"isDominant" === true and d == 1 then Phi#"isBirational" = true;
    d
);

multidegree (ZZ,RationalMap) := (i,Phi) -> (
    s := # factor Phi;
    d := toList(s:1);
    Y := ambient target Phi;
    X := source Phi;
    if i < 0 or i > dim X then error("expected an integer between 0 and "|toString(dim X));
    if i == dim X then return degree X;
    F := Phi^* projectiveVariety(ideal apply(dim X - i,l -> random(d,ring Y)),MinimalGenerators=>true,Saturate=>false);
    if dim F == i then return degree F else return 0;
);

multidegree (Nothing,RationalMap) := (nu,Phi) -> reverse for i to dim source Phi list multidegree(i,Phi);

degree (RationalMap,Option) := (Phi,opt) -> (
    o := toList opt;
    if not(#o == 2 and first o === Strategy) then error "Strategy is the only available option for degree(RationalMap)";
    if last o =!= "random point" and last o =!= "0-th projective degree" then error "available strategies are: \"random point\" and \"0-th projective degree\"";
    if last o == "random point" then (
        F := Phi^* Phi (point source Phi);
        if dim F > 0 then return 0 else return degree F;
    ) else (
        d := multidegree(0,Phi);
        if d == 0 or d == 1 then return d;
        return lift(d/(degree image Phi),ZZ);
    );
);

projectiveDegrees RationalMap := o -> Phi -> (
    if o.NumDegrees < 0 then return {};
    r := dim source Phi;
    ll := {(r - min(r,o.NumDegrees))..r};
    certificate := "Certify: output certified!"|newline;
    if Phi#"multidegree" =!= null then (if o.Certify and o.Verbose then <<certificate; return (Phi#"multidegree")_ll);
    if o.Certify or # shape source Phi > 1 or # shape target Phi > 1 then (
        graph(Phi,BlowUpStrategy=>o.BlowUpStrategy);
        d := multidegree Phi;
        if o.Certify and o.Verbose then <<certificate;
        return d_ll;
    ) else return projectiveDegrees(toLegacyRationalMap Phi,Certify=>o.Certify,NumDegrees=>o.NumDegrees,BlowUpStrategy=>o.BlowUpStrategy,Verbose=>o.Verbose);
);

degreeMap RationalMap := o -> Phi -> (
    certificate := "Certify: output certified!"|newline;
    if o.Certify or Phi#"isBirational" === true or (Phi#"multidegree" =!= null and Phi#"image" =!= null) then (
        -- this ignores the option BlowUpStrategy
        d := degree Phi;
        if o.Certify and o.Verbose then <<certificate;
        return d;
    );
    if # shape target Phi == 1 then return degreeMap(toLegacyRationalMap Phi,Certify=>o.Certify,BlowUpStrategy=>o.BlowUpStrategy,Verbose=>o.Verbose);
    return degree(Phi,Strategy=>"random point");
);

baseLocus = method(TypicalValue => MultiprojectiveVariety);
baseLocus RationalMap := Phi -> (
    if Phi#"baseLocus" =!= null then return Phi#"baseLocus";
    I := lift(intersect apply(factor Phi,ideal),ring ambient source Phi);
    B := if # (source Phi)#"dimAmbientSpaces" > 1 then projectiveVariety(I,MinimalGenerators=>true,Saturate=>false) else projectiveVariety(I,MinimalGenerators=>true,Saturate=>true);
    Phi#"baseLocus" = B
);

baseLocus LegacyRationalMap := Phi -> baseLocus multirationalMap {Phi};
baseLocus LegacyMultihomogeneousRationalMap := Phi -> baseLocus multirationalMap {Phi};

isMorphism RationalMap := Phi -> dim baseLocus Phi == -1;

inverse (RationalMap,Option) := (Phi,opt) -> (
    if Phi#"inverse" =!= null then return Phi#"inverse";
    if Phi#"isBirational" === false or Phi#"isDominant" === false then error "expected a birational map";
    if Phi#"isBirational" === null then if dim source Phi != dim target Phi then (Phi#"isBirational" = false; error "expected a birational map");
    o := toList opt;
    if not(#o == 2 and first o === Verify) then error "Verify is the only available option for inverse(RationalMap)";
    b := last o;
    if b === false then b = 0 else if b === true then b = 1;
    if not (instance(b,ZZ) and b >= -1) then error "option Verify accepts true or false";
    Gr := source graph Phi;
    Sub := map(ring target Phi,ring ambient Gr,matrix{toList((numgens ring ambient source Phi):0_(ring ambient target Phi))}|(vars ring ambient target Phi));
    r := # (source Phi)#"dimAmbientSpaces";
    x := apply(take(Gr#"multigens",r),g -> matrix{g});
    d := entries diagonalMatrix toList(r:1);
    gensGr := flatten entries gens ideal Gr;
    local I; local J; local F; local psi;
    L := for i to r-1 list if ((source Phi)#"dimAmbientSpaces")_i != 0 then (
        I = select(gensGr,g -> take(degree g,r) == d_i);
        J = matrix apply(I,g -> flatten entries diff(x_i,g));
        F = entries transpose mingens kernel Sub J;
        if #F == 0 then (Phi#"isBirational" = false; error "the multi-rational map is not birational");
        psi = legacyRationalMap(first F,Dominant=>"notSimplify");
        psi#"maps" = apply(F,f -> map(source psi,target psi,f));
        psi#"map" = first psi#"maps";
        psi
    ) else (
        psi = legacyRationalMap(matrix{{1_(ring target Phi)}},Dominant=>"notSimplify");
        psi#"maps" = {psi};
        psi
    );
    Psi := multirationalMap(L,source Phi);
    setSource(target Phi,Psi);
    if b >= 2 then (check Psi; try checkRepresentatives Psi else error "something went wrong in calculating the inverse map: wrong representatives"; <<"-- representatives of "<<toString expression Psi<<" have been successfully checked!"<<endl);
    Psi#"isBirational" = true;
    Psi#"isDominant" = true;
    if b >= 1 and Phi#"isBirational" === null and Phi#"isDominant" === null then (
        if image Phi != target Phi then (Phi#"isDominant" = false; Phi#"isBirational" = false; error "the multi-rational map is not dominant");
        Phi#"isDominant" = true;
    );
    if b >= 1 and Phi#"isBirational" === null then (
        if degree Phi != 1 then (Phi#"isBirational" = false; error("the multi-rational map is not birational, its degree is "|toString(degree Phi)));
        Phi#"isBirational" = true;
    );
    if b >= 3 then (if Phi * Psi != 1 then error "something went wrong in calculating the inverse map: the composition of the maps is not identity"; <<"-- composition of "<<toString expression Phi<<" with "<<toString expression Psi<<" has been successfully verified!"<<endl);
    if b >= 4 then (if Psi * Phi != 1 then error "something went wrong in calculating the inverse map: the composition of the maps is not identity"; <<"-- composition of "<<toString expression Psi<<" with "<<toString expression Phi<<" has been successfully verified!"<<endl);
    if Phi#"isBirational" === true or b == -1 then (
        if b == -1 then (Phi#"isDominant" = true; Phi#"isBirational" = true);
        (last graph Phi)#"isBirational" = true;
        (last graph Phi)#"isDominant" = true;
        Phi#"inverse" = Psi;
        Psi#"inverse" = Phi;
        Psi#"graph" = reverseGraph graph Phi;
    );
    return Psi;
);

inverse RationalMap := Phi -> inverse(Phi,Verify=>true);
inverse (LegacyMultihomogeneousRationalMap,Option) := (Phi,opt) -> inverse(multirationalMap {Phi},opt);
inverse LegacyMultihomogeneousRationalMap := Phi -> inverse(Phi,Verify=>true);

inverse2 = method(TypicalValue => RationalMap);
inverse2 (RationalMap,Option) := (Phi,opt) -> (
    if Phi#"inverse" =!= null or Phi#"graph" =!= null then return inverse(Phi,opt);
    G := projectiveVariety(quotient SymmIdeal Phi,MinimalGenerators=>false,Saturate=>false); -- warning: this may not be multi-saturated
    (r,s) := (# (source Phi)#"dimAmbientSpaces", # (target Phi)#"dimAmbientSpaces");
    Phi' := multirationalMap(factor Phi,target Phi); Phi'#"source" = source Phi;
    Phi'#"graph" = (multirationalMap(take(projections G,r),source Phi'), multirationalMap(take(projections G,-s),target Phi'));
    Phi'#"isBirational" = null;
    Psi := inverse(Phi',Verify=>false);
    err := "not able to get an inverse map by using dedicated algorithm for the multi-linear type case; try using the general function inverse";
    b := last toList opt;
    if b === true or b === -1 then (
        if b === true then (
            try checkRepresentatives Psi else error(err|"(*)");
            if not(Phi * Psi == 1 and Psi * Phi == 1) then error(err|"()");
        );
        Phi#"isBirational" = true;
        Phi#"isDominant" = true;
        Psi#"isBirational" = true;
        Psi#"isDominant" = true;
        Phi#"inverse" = Psi;
        Psi#"inverse" = Phi;
    );
    return Psi;
);

inverse2 RationalMap := Phi -> inverse2(Phi,Verify=>true);
inverse2 (LegacyMultihomogeneousRationalMap,Option) := (Phi,opt) -> inverse2(multirationalMap {Phi},opt);
inverse2 LegacyMultihomogeneousRationalMap := Phi -> inverse2(Phi,Verify=>true);

forceInverseMap (RationalMap,RationalMap) := (Phi,Psi) -> ( -- to be improved
    if Phi#"inverse" =!= null or Psi#"inverse" =!= null then error "not permitted to reassign inverse rational map";
    if source Phi =!= target Psi or target Phi =!= source Psi then error "incompatible target and source";
    Phi#"isBirational" = true;
    Phi#"isDominant" = true;
    Psi#"isBirational" = true;
    Psi#"isDominant" = true;
    Phi#"inverse" = Psi;
    Psi#"inverse" = Phi;
);

isIsomorphism RationalMap := Phi -> (
    if dim source Phi != dim target Phi or Phi#"isBirational" === false or Phi#"isDominant" === false then return false;
    if not isMorphism Phi then return false;
    isMorphism inverse(Phi,Verify=>true)
);

RationalMap | MultiprojectiveVariety := (Phi,X) -> (
    if X === source Phi then return Phi;
    if X.cache#?("restrictionOfMap",Phi) then return X.cache#("restrictionOfMap",Phi);
    if ring ideal source Phi =!= ring ideal X then error "expected a subvariety in the ambient space of the source";
    if not isSubset(X,source Phi) then error "expected a subvariety of the source";
    I := multirationalMap(X,source Phi,false);
    X.cache#("restrictionOfMap",Phi) = I * Phi
);

RationalMap | List := (Phi,d) -> (
    if not(# d == # (source Phi)#"dimAmbientSpaces" and all(d,i->instance(i,ZZ) and i>=0)) then error("expected a list of "|toString(# (source Phi)#"dimAmbientSpaces")|" non-negative integer(s) to indicate the degree of a hypersurface in the source");
    Phi|((source Phi) * projectiveVariety ideal random(d,ring ambient source Phi))
);

LegacyRationalMap | MultiprojectiveVariety := (Phi,X) -> (multirationalMap Phi)|X;
LegacyMultihomogeneousRationalMap | MultiprojectiveVariety := (Phi,X) -> (multirationalMap Phi)|X;

RationalMap || MultiprojectiveVariety := (Phi,Y) -> (
    if Y === target Phi then return Phi;
    if Y.cache#?("corestrictionOfMap",Phi) then return Y.cache#("corestrictionOfMap",Phi);
    X := Phi^* Y;
    I := multirationalMap(X,source Phi,false);
    Y.cache#("corestrictionOfMap",Phi) = multirationalMap(I * Phi,Y)
);

RationalMap || List := (Phi,d) -> (
    if not(# d == # (target Phi)#"dimAmbientSpaces" and all(d,i->instance(i,ZZ) and i>=0)) then error("expected a list of "|toString(# (target Phi)#"dimAmbientSpaces")|" non-negative integer(s) to indicate the degree of a hypersurface in the target");
    Phi||((target Phi) * projectiveVariety ideal random(d,ring ambient target Phi))
);

LegacyRationalMap || MultiprojectiveVariety := (Phi,Y) -> (multirationalMap Phi)||Y;
LegacyMultihomogeneousRationalMap || MultiprojectiveVariety := (Phi,Y) -> (multirationalMap Phi)||Y;

super RationalMap := Phi -> multirationalMap(Phi,ambient target Phi);

trim LegacyRationalMap := o -> Phi -> legacyRationalMap(gens trim image matrix Phi,Dominant=>"notSimplify");
trim LegacyMultihomogeneousRationalMap := o -> Phi -> legacyRationalMap(gens trim image matrix Phi,Dominant=>"notSimplify");
trim RationalMap := o -> Phi -> multirationalMap apply(factor Phi,trim);

RationalMap | RationalMap := (Phi,Psi) -> (
    if source Phi =!= source Psi then error "expected multi-rational maps with the same source";
    multirationalMap((factor Phi)|(factor Psi),(target Phi) ** (target Psi))
);

LegacyRationalMap | RationalMap := (Phi,Psi) -> (multirationalMap {Phi})|Psi;
RationalMap | LegacyRationalMap := (Phi,Psi) -> Phi|(multirationalMap {Psi});
LegacyMultihomogeneousRationalMap | RationalMap := (Phi,Psi) -> (multirationalMap {Phi})|Psi;
RationalMap | LegacyMultihomogeneousRationalMap := (Phi,Psi) -> Phi|(multirationalMap {Psi});

LegacyRationalMap | LegacyRationalMap := (Phi,Psi) -> (multirationalMap {Phi})|(multirationalMap {Psi});
LegacyMultihomogeneousRationalMap | LegacyRationalMap := (Phi,Psi) -> (multirationalMap {Phi})|(multirationalMap {Psi});
LegacyRationalMap | LegacyMultihomogeneousRationalMap := (Phi,Psi) -> (multirationalMap {Phi})|(multirationalMap {Psi});
LegacyMultihomogeneousRationalMap | LegacyMultihomogeneousRationalMap := (Phi,Psi) -> (multirationalMap {Phi})|(multirationalMap {Psi});

RationalMap || RationalMap := (Phi,Psi) -> (
    X := source Phi; Y := source Psi;
    XxY := X ** Y;
    r := # X#"dimAmbientSpaces";
    s := # Y#"dimAmbientSpaces";
    pX := multirationalMap(take(projections XxY,r),X);
    pY := multirationalMap(take(projections XxY,-s),Y);
    Eta := (pX * Phi) | (pY * Psi);
    return setSource(XxY,Eta);
);

LegacyRationalMap || RationalMap := (Phi,Psi) -> (multirationalMap {Phi})||Psi;
RationalMap || LegacyRationalMap := (Phi,Psi) -> Phi||(multirationalMap {Psi});
LegacyMultihomogeneousRationalMap || RationalMap := (Phi,Psi) -> (multirationalMap {Phi})||Psi;
RationalMap || LegacyMultihomogeneousRationalMap := (Phi,Psi) -> Phi||(multirationalMap {Psi});

LegacyRationalMap || LegacyRationalMap := (Phi,Psi) -> (multirationalMap {Phi})||(multirationalMap {Psi});
LegacyMultihomogeneousRationalMap || LegacyRationalMap := (Phi,Psi) -> (multirationalMap {Phi})||(multirationalMap {Psi});
LegacyRationalMap || LegacyMultihomogeneousRationalMap := (Phi,Psi) -> (multirationalMap {Phi})||(multirationalMap {Psi});
LegacyMultihomogeneousRationalMap || LegacyMultihomogeneousRationalMap := (Phi,Psi) -> (multirationalMap {Phi})||(multirationalMap {Psi});

degreeSequence = method();
degreeSequence LegacyRationalMap := phi -> new Array from apply(maps phi,F -> (u := unique degrees ideal compress toMatrix F; if #u != 1 then error "internal error encountered"; unsequence toSequence first u));
degreeSequence LegacyMultihomogeneousRationalMap := phi -> new Array from apply(maps phi,F -> (u := unique degrees ideal compress toMatrix F; if #u != 1 then error "internal error encountered"; unsequence toSequence first u));
degreeSequence RationalMap := Phi -> apply(factor Phi,degreeSequence);

degreeOfDefiningForms = method();
degreeOfDefiningForms RationalMap := Phi -> (
    unsequence toSequence for f in factor Phi list (
        d := unique degrees ideal compress matrix f;
        if #d != 1 then return;
        unsequence toSequence first d
    )
);

permute (MultiprojectiveVariety,List) := (X,l) -> (
    if not all(l,i -> instance(i,ZZ)) then error "expected a list of integers";
    d := # X#"dimAmbientSpaces";
    if sort l != toList(0 .. d-1) then error("expected a permutation of the set "|toString toList(0 .. d-1));
    m := X#"multigens";
    m' := for i to d-1 list m_(l_i);
    K := coefficientRing X;
    D := entries diagonalMatrix toList(d : 1);
    R := K[flatten m',Degrees=>apply(d,i -> #(m'_i) : D_i)];
    X' := projectiveVariety(sub(ideal X,R),MinimalGenerators=>true,Saturate=>false);
    check multirationalMap(apply(m',x -> legacyRationalMap sub(matrix{x},ring X)),X')
);

showMapNet = Phi -> (
    F := factor Phi;
    n := # F;
    S := "-- multi-rational map --"||("source: "|nicePrint(ring source Phi))||("target: "|nicePrint(ring target Phi));
    for i to n-1 do (
        S = S||"-- rational map "|toString(i+1)|"/"|toString(n)|" -- ";
        if (F_i)#"maps" === null
        then S = S||"map "|toString(i+1)|"/"|toString(n)|", one of its representatives:"||nicePrint(entries F_i)
        else if #((F_i)#"maps") == 1
        then S = S||"map "|toString(i+1)|"/"|toString(n)|", unique representative:"||nicePrint(entries F_i)
        else for j to #((F_i)#"maps")-1 do S = S||"map "|toString(i+1)|"/"|toString(n)|", representative "|toString(j+1)|"/"|toString(#((F_i)#"maps"))|":"||nicePrint(flatten entries toMatrix ((F_i)#"maps")_j);
    );
    S
);
showMapTex = Phi -> (
    texCol := L -> "\\left[\\begin{array}{l}" | demark("\\\\",apply(L,texMath)) | "\\end{array}\\right]";
    texPoint := L -> (C := apply(L,texCol); if #C == 1 then first C else "(" | demark(",\\,",C) | ")");
    X := last netTexDescription(source Phi,"UseName"=>true,"Short"=>true);
    Y := last netTexDescription(target Phi,"UseName"=>true,"Short"=>true);
    f := if hasAttribute(Phi,ReverseDictionary) then (texMath getAttribute(Phi,ReverseDictionary)) | "\\colon " else "";
    p := texPoint (source Phi)#"multigens";
    fp := texPoint entries Phi;
    "\\begin{aligned}" | f | X | " &\\dashrightarrow " | Y | "\\\\" | newline | p | " &\\longmapsto " | fp | "\\end{aligned}"
);

NetTexMath = new Type of HashTable;
netTexMath = (n,t) -> new NetTexMath from {"net" => n, "tex" => t};
net NetTexMath := x -> x#"net";
texMath NetTexMath := x -> x#"tex";
NetTexMath#{Standard,AfterPrint} = NetTexMath#{Standard,AfterNoPrint} =
NetTexMath#{WebApp,AfterPrint} = NetTexMath#{WebApp,AfterNoPrint} = x -> null;
toString NetTexMath := x -> toString net x;
NetTexMath == NetTexMath := (x,y) -> toString x == toString y;
NetTexMath == String := (x,s) -> toString x == s;
String == NetTexMath := (s,x) -> s == toString x;

show RationalMap := Phi -> netTexMath(showMapNet Phi,showMapTex Phi);
show LegacyRationalMap := Phi -> show multirationalMap {Phi};
show LegacyMultihomogeneousRationalMap := Phi -> show multirationalMap {Phi};

rationalMap MultiprojectiveVariety := o -> X -> setSource(ambientVariety X,multirationalMap legacyRationalMap(idealOfSubvariety X,Dominant=>o.Dominant));
rationalMap (MultiprojectiveVariety,List) := o -> (X,l) -> setSource(ambientVariety X,multirationalMap legacyRationalMap(idealOfSubvariety X,l,Dominant=>o.Dominant));
rationalMap (MultiprojectiveVariety,ZZ) := o -> (X,a) -> setSource(ambientVariety X,multirationalMap legacyRationalMap(idealOfSubvariety X,a,Dominant=>o.Dominant));
rationalMap (MultiprojectiveVariety,ZZ,ZZ) := o -> (X,a,b) -> setSource(ambientVariety X,multirationalMap legacyRationalMap(idealOfSubvariety X,a,b,Dominant=>o.Dominant));

PairOfVarieties = new Type of List;
MultiprojectiveVariety _ MultiprojectiveVariety := (X,Y) -> (
    if ring ideal X =!= ring ideal Y then error "expected varieties in the same ambient multi-projective space";
    new PairOfVarieties from {X,Y}
);
ideal PairOfVarieties := Z -> trim sub(ideal Z#0,ring Z#1);
rationalMap PairOfVarieties := o -> X -> setSource(X#1,multirationalMap legacyRationalMap(ideal X,Dominant=>o.Dominant));
rationalMap (PairOfVarieties,List) := o -> (X,l) -> setSource(X#1,multirationalMap legacyRationalMap(ideal X,l,Dominant=>o.Dominant));
rationalMap (PairOfVarieties,ZZ) := o -> (X,a) -> setSource(X#1,multirationalMap legacyRationalMap(ideal X,a,Dominant=>o.Dominant));
rationalMap (PairOfVarieties,ZZ,ZZ) := o -> (X,a,b) -> setSource(X#1,multirationalMap legacyRationalMap(saturate (ideal X)^b,a,Dominant=>o.Dominant));

clean RationalMap := Phi -> setSource(source Phi,multirationalMap(apply(factor Phi,clean),target Phi));
clean LegacyRationalMap := phi -> legacyRationalMap(map(source phi,target phi,matrix phi),Dominant=>"notSimplify");
clean LegacyMultihomogeneousRationalMap := phi -> legacyRationalMap(map(source phi,target phi,matrix phi),Dominant=>"notSimplify");

RationalMap ** Ring := (Phi,K) -> (
   if not isField K then error "expected a field";
   if (char coefficientRing Phi =!= char K and char coefficientRing Phi =!= 0) then error "characteristic not valid";
   X := (source Phi) ** K;
   Y := (target Phi) ** K;
   F := apply(factor Phi,projections Y,(f,p) -> legacyRationalMap(map(ring X,target p,sub(lift(matrix f,ring ambient source Phi),vars ring ambient X)),Dominant=>"notSimplify"));
   Psi := setSource(X,multirationalMap(F,Y));
   Psi#"isDominant" = Phi#"isDominant";
   Psi#"isBirational" = Phi#"isBirational";
   return Psi;
);

RationalMap << MultiprojectiveVariety := (Phi,Y) -> (
    if coefficientRing Phi =!= coefficientRing Y then error "different coefficient rings encountered";
    if not (# shape target Phi == # shape Y and all(shape target Phi,shape Y,(i,j) -> i <= j)) then error "shapes not compatible";
    L := apply(apply(factor Phi,matrix),shape Y,(M,d) -> M|matrix{toList(d+1-(numColumns M) : 0_(ring M))});
    check setSource(source Phi,rationalMap(L,Y))
);
MultiprojectiveVariety << MultiprojectiveVariety := (X,Y) -> (1_X) << Y;

rationalMap (MultiprojectiveVariety,Tally) := o -> (X,E) -> (
    D := applyPairs(E,(k,v) -> if instance(k,MultiprojectiveVariety) then (idealOfSubvariety k,v) else (k,v));
    f := multirationalMap legacyRationalMap(ring X,D,Dominant=>o.Dominant);
    return setSource(X,f);
);

rationalMap (MultiprojectiveVariety,Tally,List) := o -> (X,D,d) -> (
    D = applyPairs(D,(F,m) -> if not isSubset(F,X) then (F*X,m) else (F,m));
    Y := ⋃ for p in pairs D list (last p) * (first p);
    V := X * random(d,Y);
    W := V\Y;
    rationalMap(W_X,d,Dominant=>o.Dominant)
);
rationalMap (EmbeddedProjectiveVariety,Tally,ZZ) := o -> (X,D,d) -> rationalMap(X,D,{d},Dominant=>o.Dominant);

GrassmannianVariety = new Type of EmbeddedProjectiveVariety;

globalAssignment GrassmannianVariety;

GrassmannianVariety.synonym = "Grassmannian variety";

GG = method();

GG (ZZ,EmbeddedProjectiveVariety) := (k,P) -> (
    if P.cache#?(k,GrassmannianVariety) then return P.cache#(k,GrassmannianVariety);
    if codim P > 0 then error "expected a projective space";
    if k < 0 then error "expected a non-negative integer";
    if k > dim P then error("expected an integer not exceeding "|(toString dim P));
    G := new GrassmannianVariety from projectiveVariety(Grass(k,dim P,coefficientRing P,Variable=>ring P),Saturate=>false);
    (ring G)#GrassmannianVariety = G;
    (ideal G).cache#GrassmannianVariety = G;
    G.cache#"top" = G;
    G.cache#"singularLocus" = 0_G;
    G#"ProjectiveSpace" = P;
    G#"dimLinearSpaces" = k;
    G.cache#"displayExpression" = netTexDescription(G,"UseName"=>false,"Short"=>true);
    P.cache#(k,GrassmannianVariety) = G
);
GG (Ring,ZZ,ZZ) := (K,k,n) -> GG(k,projectiveVariety Grass(0,n,K,Variable=>"x"));
GG (ZZ,ZZ) := (k,n) -> GG(if PP.ring === null then QQ else PP.ring,k,n);
GG EmbeddedProjectiveVariety := X -> (
    if instance(X,GrassmannianVariety) then return X;
    if not isGrass X then error "expected a Grassmannian variety";
    Y := GG X.cache#"GrassInfo";
    if ring Y =!= ring X then error "internal error encountered";
    return Y;
);
GG Ring := R -> GG projectiveVariety(R,Saturate=>false);

GG (ZZ,RationalMap) := (k,Phi) -> (
    if not(# shape source Phi == 1 and # shape target Phi == 1 and codim source Phi == 0 and codim target Phi == 0 and dim source Phi == dim target Phi and first max degrees ideal matrix Phi == 1)
    then error "expected an automorphism of a projective space";
    A := coefficients toLegacyRationalMap Phi;
    K := coefficientRing Phi;
    n := dim source Phi;
    x := local x;
    R := K[x_(0,0)..x_(n,k)];
    M := genericMatrix(R,k+1,n+1);
    N := M * transpose A;
    mM := matrix{apply(subsets(n+1,k+1),m -> det submatrix(M,m))};
    B := matrix apply(subsets(n+1,k+1),m -> linearCombination(det submatrix(N,m),mM));
    G := GG(k,source Phi);
    Psi := multirationalMap({legacyRationalMap(ring G,ring G,(vars ring ambient G) * transpose B)},G);
    if source Psi =!= G then error "internal error encountered";
    return Psi;
);
GG (ZZ,LegacyRationalMap) := (k,Phi) -> GG(k,multirationalMap Phi);

linearCombination = method();
linearCombination (RingElement,Matrix) := (F,I) -> (
    if not(ring F === ring I and isPolynomialRing ring I and numRows I === 1) then error "internal error encountered";
    K := coefficientRing ring I;
    n := numgens ring I -1;
    m := numColumns I;
    a := local a;
    Ka := K[a_1..a_m];
    x := local x;
    Ra := Ka[x_0..x_n];
    M := (matrix {{sub(F,vars Ra)}}) - ((vars Ka) * transpose sub(I,vars Ra));
    E := trim ideal sub(last coefficients M,Ka);
    H := sub(transpose last coefficients(gens E,Monomials=>((vars Ka)|matrix{{1_Ka}})),K);
    flatten entries solve(submatrix'(H,{m}),-submatrix(H,{m}))
);

chowRing = method();
chowRing (ZZ,GrassmannianVariety) := (m,G) -> (
    if not G.cache#?(m,"ChowRing") then (
        k := G#"dimLinearSpaces";
        n := dim G#"ProjectiveSpace";
        L := rsort select(apply(toList (set toList(0..(n-k)))^**(k+1),l -> toList deepSplice l),l -> l == rsort l and sum l == m);
        s := local s;
        G.cache#(m,"ChowRing") = ZZ[apply(L,l -> s_(unsequence toSequence l))];
    );
    G.cache#(m,"ChowRing")
);

dimdegree = X -> if dim X == -1 then 0 else if dim X == 0 then degree X else error "expected a zero-dimensional scheme";
cycleClass = method();
cycleClass EmbeddedProjectiveVariety := X -> (
    G := ambientVariety X;
    if not instance(G,GrassmannianVariety) then (
        if not isGrass G then error "expected a subvariety of some Grassmannian";
        <<"--warning: ambient variety of "<<X<<" has been changed to be a Grassmannian"<<endl;
        return cycleClass (X % GG ambientVariety X);
    );
    k := G#"dimLinearSpaces";
    n := dim G#"ProjectiveSpace";
    m := (dim G) - (dim X);
    sum(gens chowRing(m,G),g -> g * dimdegree(X * schubertCycle(toList(k+1:n-k) - toList reverse last baseName g,G)))
);

schubertCycle = method(Options => {Standard => false});
schubertCycle (VisibleList,GrassmannianVariety) := o -> (a,G) -> (
    k' := G#"dimLinearSpaces";
    n' := dim G#"ProjectiveSpace";
    a = toList a;
    n := n'+1;
    k := #a;
    if not (all(a,j -> instance(j,ZZ)) and rsort a == a and first a <= n-k and last a >= 0 and k == k'+1) then error("expected a nonincreasing sequence of "|toString(k'+1)|" nonnegative integers bounded by "|toString(n'-k'));
    a = prepend(null,a);
    V := completeFlag(G,Standard=>o.Standard);
    S := makeSubvariety trim sum for i from 1 to k list idealOfSubvariety tangentialChowForm(V_(n-k+i-a_i),i-1,k-1,SingularLocus=>0_(first V));
    try return makeSubvariety(S,G,Verify=>true) else error "something went wrong with the ambient Grassmannian of the Schubert cycle";
);

completeFlag = method(Options => {Standard => false});
completeFlag GrassmannianVariety := o -> G -> (
    P := G#"ProjectiveSpace";
    L := if o.Standard then gens ring P else apply(1+dim P,i -> random(1,ring P));
    V := append(reverse for i to dim P list projectiveVariety(ideal take(L,i+1),Saturate=>false),P);
    if apply(V,dim) =!= toList(-1 .. dim P) then (
        <<"--warning: re-running completeFlag"<<endl;
        return completeFlag(G,Standard=>o.Standard);
    );
    return V;
);

QuadricFibration = new Type of RationalMap;
globalAssignment QuadricFibration;
QuadricFibration.synonym = "quadric fibration";
quadricFibration = method(TypicalValue => QuadricFibration, Options => {Verify => true});
quadricFibration RationalMap := o -> h -> (
    if o.Verify then (
        if not(instance(target h,EmbeddedProjectiveVariety) and codim target h == 0) then error "expected a rational map to a projective space";
        F := h^* point target h;
        if degree F != 2 then error "expected a quadric fibration";
    );
    new QuadricFibration from h
);
discriminant (QuadricFibration,Boolean) := o -> (h,verb) -> (
    if h.cache#?"discriminantLocusOfQuadricFibration" then return h.cache#"discriminantLocusOfQuadricFibration";
    K := coefficientRing h;
    a := local a;
    n := dim ambient target h;
    Ka := frac(K[a_0..a_(n-1)]);
    ha := h ** Ka;
    pa := projectiveVariety minors(2,(vars ring ambient target ha)||((vars Ka)|1));
    if verb then <<"-- starting computation of the generic fiber..."<<endl;
    F := ha^* pa;
    if # shape F >= 2 or instance(F,WeightedProjectiveVariety) then F = (segreEmbedding ambient F) F;
    l := parametrize linearSpan F;
    G := l^^ F;
    if not(numgens ideal G == 1 and first degree (ideal G)_0 == 2) then error "expected generic fiber to be a quadric";
    if verb then <<"-- computation of the generic fiber successfully completed."<<endl;
    G = (ideal G)_0;
    D := associatedSymmetricMatrix G;
    den := lcm apply(flatten entries D,denominator);
    detD := det sub(den * D,ring den);
    b := local b;
    Kab := K[a_0..a_(n-1),b];
    Y := projectiveVariety sub(homogenize(ideal sub(detD,Kab),b),vars ring ambient target h);
    if dim Y == 0 then return (h.cache#"discriminantLocusOfQuadricFibration" = Y);
    if verb then <<"-- verifying the computation of the discriminant locus"<<endl;
    local Fib;
    Ds := select(decompose Y, Z -> (Fib = h^* point Z; if not (degree Fib == 2 and dim Fib == dim source h - dim target h) then error "internal error encountered: expected a quadric as fiber"; dim singularLocus Fib >= 0));
    h.cache#"discriminantLocusOfQuadricFibration" = if #Ds == 0 then 0_(target h) else sum Ds
);
discriminant QuadricFibration := o -> h -> discriminant(h,true);
associatedSymmetricMatrix = method();
associatedSymmetricMatrix RingElement := Q -> (
    if not (isPolynomialRing ring Q and first degree Q == 2 and isHomogeneous Q) then error "expected a quadratic form";
    x := gens ring Q;
    M := matrix apply(x,u->apply(x,t-> 2^(-1) * coefficient(u*t,Q)));
    M = M + 2^(-1) * diagonalMatrix(apply(x,u->coefficient(u^2,Q)));
    if (matrix{x} * M * transpose(matrix{x}))_(0,0) != Q then error "internal error encountered: wrong symmetric matrix";
    return M
);

-- Some auxiliary functions for other packages
internalProjection = method();
internalProjection EmbeddedProjectiveVariety := (cacheValue "internalProjection") (X -> image rationalMap (point X)_X);
internalProjection (ZZ,EmbeddedProjectiveVariety) := (n,X) -> (for i to n-1 do X = internalProjection X; return X);
externalProjection = method();
externalProjection EmbeddedProjectiveVariety := (cacheValue "externalProjection") (X -> image rationalMap (point ambient X)_X);
externalProjection (ZZ,EmbeddedProjectiveVariety) := (n,X) -> (for i to n-1 do X = externalProjection X; return X);
nodalProjection = method();
nodalProjection EmbeddedProjectiveVariety := (cacheValue "nodalProjection") (X -> image rationalMap (point linearSpan(point X + point X))_X);
nodalProjection (ZZ,EmbeddedProjectiveVariety) := (n,X) -> (for i to n-1 do X = nodalProjection X; return X);
hyperplaneSection = method();
hyperplaneSection EmbeddedProjectiveVariety := (cacheValue "hyperplaneSection") (X -> (parametrize random(1,0_X))^* X);
hyperplaneSection (ZZ,EmbeddedProjectiveVariety) := (n,X) -> (for i to n-1 do X = hyperplaneSection X; return X);

setSource = (X,F) -> (
    if ring source F =!= ring X then error "internal error encountered: map has an incompatible source variety";
    F#"source" = X;
    F
);

-- Hom-sets of rational maps
RAT = new Type of HashTable;
globalAssignment RAT;
RAT.synonym = "hom-set";

Hom (MultiprojectiveVariety,MultiprojectiveVariety) := opts -> (X,Y) -> (
    if coefficientRing X =!= coefficientRing Y then error "different coefficient rings encountered";
    new RAT from {
        symbol source => X,
        symbol target => Y
    }
);

Hom (Nothing,MultiprojectiveVariety) := Hom (MultiprojectiveVariety,Nothing) := Hom (Nothing,Nothing) := opts -> (X,Y) -> (
    new RAT from {
        symbol source => X,
        symbol target => Y
    }
);

netTexDescription RAT := o -> H -> (
    if o#"UseName" and hasAttribute(H,ReverseDictionary) then return (toString getAttribute(H,ReverseDictionary),texMath getAttribute(H,ReverseDictionary));
    local netSource; local texSource; local netTarget; local texTarget;
    if H.source === null then (
        netSource = "*";
        texSource = "\\ast";
    ) else (
        (netSource,texSource) = netTexDescription(H.source,"UseName"=>o#"Short","Short"=>o#"Short");
    );
    if H.target === null then (
        netTarget = "*";
        texTarget = "\\ast";
    ) else (
        (netTarget,texTarget) = netTexDescription(H.target,"UseName"=>o#"Short","Short"=>o#"Short");
    );
    dominant := H.?parent;
    if o#"Short" then (
        netDom := if dominant then ",Dominant" else "";
        texDom := if dominant then ",\\mathrm{Dominant}" else "";
        return (
            "Hom(" | netSource | "," | netTarget | netDom | ")",
            "\\operatorname{Hom}\\left(" | texSource | "," | texTarget | texDom | "\\right)"
        );
    );
    dom := if dominant then "dominant " else "";
    classORset := if H.source === null or H.target === null then "Class" else "Hom-set";
    netStr := classORset | " of " | dom | "rational maps";
    netStr = netStr | newline | "from " | (if H.source === null then "any variety" else netSource);
    netStr = netStr | newline | "to " | (if H.target === null then "any variety" else netTarget);
    texStr := "\\begin{aligned}&\\text{" | classORset | " of " | dom | "rational maps}";
    texStr = texStr | newline | "\\\\&\\text{from }" | (if H.source === null then "\\text{any variety}" else texSource);
    texStr = texStr | newline | "\\\\&\\text{to }" | (if H.target === null then "\\text{any variety}" else texTarget);
    (netStr,texStr | "\\end{aligned}")
);

expression RAT := H -> expression first netTexDescription(H,"Short"=>true); -- backward compatibility

net RAT := H -> (
    if hasAttribute(H,ReverseDictionary) then return toString getAttribute(H,ReverseDictionary);
    net first netTexDescription H
);

texMath RAT := H -> (
    if hasAttribute(H,ReverseDictionary) then return texMath getAttribute(H,ReverseDictionary);
    last netTexDescription H
);

shortTeX RAT := H -> shortTeX last netTexDescription(H,"Short"=>true);

RAT#{WebApp,AfterPrint} = RAT#{WebApp,AfterNoPrint} = H -> customWebAppAfterPrint shortTeX H;

RAT#{Standard,AfterPrint} = RAT#{Standard,AfterNoPrint} = H -> (
    << endl << concatenate(interpreterDepth:"o") << lineNumber << " : " << first netTexDescription(H,"Short"=>true) << endl;
);

toString RAT := H -> "Hom("|(toString H.source)|","|(toString H.target)|")";
makeMapsRAT := (H,L) -> (
    sh := if H.target =!= null then shape H.target else null;
    if #L > 0 and all(L,l -> instance(l,RingElement) or instance(l,ZZ)) then L = {L};
    local M; local R; local S;
    for i to #L-1 list (
        M = L_i;
        if instance(M,VisibleList) and all(M,j->instance(j,RingElement) or instance(j,ZZ)) then M = matrix{toList M};
        if not (instance(M,Matrix) and numRows M == 1) then error "expected a list of row matrices or a nested list of lists";
        if sh =!= null then (if numColumns M != sh_i + 1 then error("expected a list of "|toString(#sh)|" row matrice(s) of length(s) "|toString(apply(sh,i->i+1))));
        M = toMap M;
        R = if H.source =!= null then ring H.source else target M;
        S = if H.target =!= null then target (projections ambient H.target)_i else source M;
        map(R,S,toMatrix M)
    )
);
RAT List := (H,L) -> (
    if #L==0 then (if H.source =!= null and (H.target === null or dim ambient H.target == -1) then return rationalMap((0_(H.source))_(H.source),toList(# shape H.source : -1)) else error "expected a nonempty list");
    if H.target =!= null and # shape H.target == 1 and #L != 1 then (
        n := numgens ring ambient H.target;
        if #L == n and all(L,l -> instance(l,RingElement) or instance(l,ZZ))
        then return H({L})
        else error("expected a list of "|toString(n)|" polynomial(s)");
    );
    if H.target =!= null then (if #L != # shape H.target then error("expected a list of length "|toString(# shape H.target)));
    f := rationalMap makeMapsRAT(H,L);
    if H.target =!= null then f = multirationalMap(f,H.target);
    if H.source =!= null then f = setSource(H.source,f);
    return f;
);
RAT Tally := (H,D) -> (
    if H.source === null then error "hom-set of rational maps has not fixed source";
    f := rationalMap(H.source,D);
    if H.target === null then f else multirationalMap(f,H.target)
);
RAT Sequence := (H,S) -> (
    if #S == 0 then error "expected a nonempty sequence";
    if H.source === null then error "hom-set of rational maps has not fixed source";
    local f;
    if #S == 2 and instance(S_0,Tally) and (instance(S_1,List) or instance(S_1,ZZ)) then (
        f = rationalMap(H.source,S_0,S_1);
        if H.target === null then return f else return multirationalMap(f,H.target);
    );
    if #S == 2 and instance(S_0,MultiprojectiveVariety) and (instance(S_1,List) or instance(S_1,ZZ)) then (
        f = rationalMap((S_0)_(H.source),S_1);
        if H.target === null then return f else return multirationalMap(f,H.target);
    );
    if #S == 3 and instance(S_0,MultiprojectiveVariety) and instance(S_1,ZZ) and instance(S_2,ZZ) then (
        f = rationalMap((S_0)_(H.source),S_1,S_2);
        if H.target === null then return f else return multirationalMap(f,H.target);
    );
    error "not valid input";
);
RAT MultiprojectiveVariety := (H,Z) -> (
    if H.source === null then error "hom-set of rational maps has not fixed source";
    f := rationalMap(Z_(H.source));
    if H.target === null then f else multirationalMap(f,H.target)
);
member (RationalMap,RAT) := (f,H) -> (if H.source =!= null then source f === H.source else true) and (if H.target =!= null then target f === H.target else true);
DomRAT = new Type of RAT;
globalAssignment DomRAT;
DomRAT.synonym = "hom-set";
Hom (MultiprojectiveVariety, Symbol) := Hom (Nothing, Symbol) := opts -> (X, s) -> (
    if s =!= Dominant then error "expected symbol Dominant, or no symbols";
    new DomRAT from {
        symbol source => X,
        symbol target => null,
        symbol parent => Hom(X,)
    }
);
DomRAT Thing := (H,T) -> rationalMap(H.parent T,Dominant=>true);
member (RationalMap,DomRAT) := (f,H) -> member(f,H.parent) and image f == target f;

-- Virtual rational maps
VirtualRationalMap = new Type of RationalMap;
globalAssignment VirtualRationalMap;
VirtualRationalMap.synonym = "virtual rational map";

virtualRationalMap = method(TypicalValue => VirtualRationalMap);
virtualRationalMap (MultiprojectiveVariety,MultiprojectiveVariety) := (X,Y) -> (
    H := Hom(X,Y);
    z := 0_(ring X);
    Phi := new VirtualRationalMap from H apply(shape Y, i -> toList((i+1):z));
    Phi.cache#"isMaterializable" = false;
    Phi.cache#"CompositionFactors" = {Phi};
    Phi
);

compositionFactors = method();
compositionFactors VirtualRationalMap := Phi -> Phi.cache#"CompositionFactors";

factor VirtualRationalMap := o -> Phi -> error "operation requires a concrete representation, but the rational map is virtual";

virtualCompose = method(TypicalValue => VirtualRationalMap);
virtualCompose List := L -> (
    if #L == 0 then error "expected a nonempty list of multi-rational maps";
    if not all(L, f -> instance(f,RationalMap)) then error "expected a list of multi-rational maps";
    L = flatten apply(L, f -> if instance(f,VirtualRationalMap) then compositionFactors f else f);
    if #L == 1 then return first L;
    -- for i to #L-2 do if target L_i =!= source L_(i+1) then error "maps are not composable: incompatible source and target";
    for i to #L-2 do if ring ambient target L_i =!= ring ambient source L_(i+1) then error "maps are not composable: incompatible source and target";
    Phi := virtualRationalMap(source first L,target last L);
    Phi.cache#"isMaterializable" = all(L, f -> (not instance(f,VirtualRationalMap)) or f.cache#"isMaterializable");
    Phi.cache#"CompositionFactors" = L;
    Phi
);

VirtualRationalMap * VirtualRationalMap :=
VirtualRationalMap * RationalMap :=
RationalMap * VirtualRationalMap := (Phi,Psi) -> virtualCompose {Phi,Psi};
RationalMap @@ RationalMap := (Phi,Psi) -> virtualCompose {Phi,Psi};

RationalMap @@ ZZ := (Phi,n) -> (
    if n =!= 1 then error "encountered integer other than 1 in virtualizing a multi-rational map";
    if instance(Phi,VirtualRationalMap) then return Phi;
    Psi := virtualRationalMap(source Phi,target Phi);
    Psi.cache#"isMaterializable" = true;
    Psi.cache#"MaterializedVirtualRationalMap" = Phi;
    Psi#"image" = Phi#"image";
    Psi#"isDominant" = Phi#"isDominant";
    Psi#"isBirational" = Phi#"isBirational";
    Psi#"inverse" = Phi#"inverse";
    Psi
);

super VirtualRationalMap := Phi -> (
    if target Phi === ambient target Phi then return Phi;
    i := multirationalMap(target Phi,ambient target Phi);
    i#"image" = target Phi;
    Psi := virtualCompose {Phi,i};
    Psi#"image" = Phi#"image";
    if Psi#"image" === null and Phi#"isDominant" === true then Psi#"image" = target Phi;
    Psi
);

virtualInverse = method();
virtualInverse RationalMap := Phi -> (
    if Phi#"inverse" =!= null then return Phi#"inverse";
    if Phi#"isBirational" === false or Phi#"isDominant" === false or dim source Phi != dim target Phi then error "expected a (virtual) birational map";
    if not instance(Phi,VirtualRationalMap) then (
        Psi := virtualRationalMap(target Phi,source Phi);
        forceInverseMap(Phi,Psi);
        return Psi;
    );
    if #(compositionFactors Phi) == 1 then return virtualRationalMap(target Phi,source Phi);
    virtualCompose reverse apply(compositionFactors Phi,virtualInverse)
);
inverse VirtualRationalMap := Phi -> virtualInverse Phi;

netTexDescription VirtualRationalMap := o -> Phi -> (
    L := compositionFactors Phi;
    local netStr; local texStr;
    if #L >= 2 then (
        netStr = (if Phi.cache#"isMaterializable" then "composition" else "virtual composition") | " of " | toString(#L) | " rational maps";
        texStr = "\\text{" | (if Phi.cache#"isMaterializable" then "composition" else "virtual composition") | " of }" | texMath(#L) | "\\text{ rational maps}";
        if o#"Short" then return (netStr,texStr);
        netStr = netStr | ":";
        texStr = "\\begin{aligned}&" | texStr | "\\text{:}";
        local netF; local texF;
        for i to #L-1 do (
            (netF,texF) = netTexDescription(L_i,"UseName"=>true,"Short"=>true);
            netStr = netStr || ("map " | toString(i+1) | ": " | netF);
            texStr = texStr | newline | "\\\\&\\text{map " | toString(i+1) | ": }" | texF;
        );
        if Phi.cache#"isMaterializable" then (
            netStr = netStr || "[ use value(oo) to materialize the composition ]";
            texStr = texStr | newline | "\\\\&[\\text{use }\\texttt{value(oo)}\\text{ to materialize the composition}]";
        );
        return (netStr,texStr | "\\end{aligned}");
    );
    (netX,texX) := netTexDescription(source Phi,"UseName"=>o#"Short","Short"=>o#"Short");
    (netY,texY) := netTexDescription(target Phi,"UseName"=>o#"Short","Short"=>o#"Short");
    if o#"Short" then (
        if Phi#"inverse" =!= null and (not instance(Phi#"inverse",VirtualRationalMap)) then (
            (netInv,texInv) := netTexDescription(Phi#"inverse","UseName"=>true,"Short"=>true);
            return (
                "virtual inverse of " | netInv,
                "\\text{virtual inverse of }" | texInv
            );
        );
        return (
            "virtual map from " | netX | " to " | netY,
            "\\text{virtual map from }" | texX | "\\text{ to }" | texY
        );
    );
    netStr = "virtual rational map:" || ("source variety: " | netX) || ("target variety: " | netY);
    texStr = "\\begin{aligned}&\\text{virtual rational map:}";
    texStr = texStr | newline | "\\\\&\\text{source variety: }" | texX;
    texStr = texStr | newline | "\\\\&\\text{target variety: }" | texY;
    (netStr,texStr | "\\end{aligned}")
);

forceImage (VirtualRationalMap,MultiprojectiveVariety) := (Phi,X) -> (
    if ambient X =!= ambient target Phi then error "expected a subvariety of the target of the map";
    if Phi#"image" =!= null then error "not permitted to reassign image of (virtual) rational map";
    Phi#"image" = X;
);

image (VirtualRationalMap,Thing) := (Phi,alg) -> (
    if Phi#"image" =!= null then return Phi#"image";
    if Phi#"isDominant" === true then return target Phi;
    L := compositionFactors Phi;
    errLog := "implementation limitation: unable to compute the image of the virtual rational map; try Phi(source Phi)";
    if #L == 1 then error errLog;
    if not all(#L-1, i -> ((L_i)#"image" =!= null and (L_i)#"image" == source L_(i+1)) or ((L_i)#"isDominant" === true and target L_i == source L_(i+1))) then error errLog;
    Phi#"image" = if alg === null then image last L else image(last L,alg)
);
image VirtualRationalMap := Phi -> image(Phi,null);

VirtualRationalMap MultiprojectiveVariety := (Phi,Z) -> (
    L := compositionFactors Phi;
    if #L >= 2 then (
        for f in L do Z = f Z;
        return Z;
    );
    -- Provisional implementation: thought specifically for computing images of curves
    -- under the inverse normalization of a surface.
    if Phi#"inverse" === null then error "cannot compute the direct image under a virtual rational map without a known inverse";
    Psi := inverse Phi;
    decZ := if Z.cache#?"Decomposition" then decompose Z else {Z};
    ⋃ for W in decZ list Psi^* W
);

VirtualRationalMap ^* := (Phi) -> MultiprojectiveVariety := (Z) -> (
    L := compositionFactors Phi;
    if #L >= 2 then (
        for f in reverse L do Z = f^* Z;
        return Z;
    );
    if Phi#"inverse" === null then error "cannot compute the inverse image under a virtual rational map without a known inverse";
    (inverse Phi) Z
);

value VirtualRationalMap := (cacheValue "MaterializedVirtualRationalMap") (Phi -> (
    if not Phi.cache#"isMaterializable" then error "virtual rational map cannot be materialized";
    product apply(compositionFactors Phi, f -> if instance(f,VirtualRationalMap) then value f else f)
));


beginDocumentation()

document {Key => {MultiprojectiveVarieties},
Headline => "Multi-projective varieties and multi-rational maps",
PARA{"This is a package for handling multi-projective varieties, that is, closed subvarieties of products of projective spaces, and rational maps between them (see ",TO MultiprojectiveVariety," and ",TO RationalMap,")."},
PARA{"It extends and supersedes the package ",TO Cremona,", which only treats ",TO2{LegacyRationalMap,"rational maps"}," from multi-projective varieties to ",EM"standard"," projective varieties, ",TEX///$X\subseteq \mathbb{P}^{k_1}\times\mathbb{P}^{k_2}\times\cdots\times\mathbb{P}^{k_n}\dashrightarrow Y\subseteq\mathbb{P}^N$///,". The class ",TO RationalMap," replaces the class ",TO LegacyRationalMap," of ",TO Cremona,", which is still used internally by this package to represent the components of multi-rational maps (up to version 5.2.1 of ",TO Cremona,", that class was called ",TT "RationalMap",", a name that now denotes the class of rational maps of this package)."},
PARA{"The simplest way to define a rational map between two multi-projective varieties ",TT"X"," and ",TT"Y"," is to apply the hom-set ",TO2{(Hom,MultiprojectiveVariety,MultiprojectiveVariety),"Hom(X,Y)"}," to the list of the defining forms (see ",TO2{(symbol SPACE,RAT,List),"defining a multi-rational map with Hom"},")."},References => {"ArXiv preprint: ",HREF{"https://arxiv.org/abs/2101.04503","Computations with rational maps between multi-projective varieties"},"."},
Subnodes => {TO MultiprojectiveVariety,TO RationalMap}}

document {Key => {MultiprojectiveVariety},
Headline => "the class of all multi-projective varieties",
PARA {"A ",EM"multi-projective variety"," is a closed subvariety of a product of projective spaces ",TEX///$\mathbb{P}^{k_1}\times\mathbb{P}^{k_2}\times\cdots\times\mathbb{P}^{k_n}$///,". This is actually the class of all closed subschemes of products of projective spaces."},
Subnodes => {TO "projectiveVariety",-- TO (projectiveVariety,Ideal),TO (projectiveVariety,Ring),
TO (projectiveVariety,List,Ring),
TO (projectiveVariety,List,List,Ring),
TO (projectiveVariety,MultidimensionalMatrix)}}

document {Key => {EmbeddedProjectiveVariety},
Headline => "the class of all embedded projective varieties",
PARA {"The ",EM"embedded projective varieties"," are exactly the ",TO2{MultiprojectiveVariety,"multi-projective varieties"}," embedded in a single projective space; so that ",TEX///$X$///," is an embedded projective variety if and only if ",TT"#"," ",TO2{(shape,MultiprojectiveVariety),"shape"},TT" X == 1","."},
EXAMPLE {
"X = PP_QQ^(2,2);",
"class X",
"Y = X ** X;",
"class Y"},
SeeAlso => {MultiprojectiveVariety,WeightedProjectiveVariety,(ambient,MultiprojectiveVariety),(shape,MultiprojectiveVariety)}}

document {Key => {WeightedProjectiveVariety},
Headline => "the class of all weighted projective varieties",
PARA {"Weighted projective varieties can be constructed using the function ",TO projectiveVariety,", just like multi- and embedded projective varieties."},
EXAMPLE {
"R = QQ[u,v,w,x,y,z,Degrees=>{{2},{1},{3},{1},{7},{5}}]/ideal((3/2)*u+6*v^2+v*x+4*x^2,(3/2)*u*v+(4/5)*v^3+w+(3/2)*u*x+(3/7)*v^2*x+3*v*x^2+(5/6)*x^3);",
"projectiveVariety R",
"describe oo"},
PARA {"Here is a shortcut to construct weighted projective spaces:"},
EXAMPLE {
"K = ZZ/65521;",
"PP_K(2,1,3,1,7,5)"},
Caveat => {"This class is currently experimental and under development."},
SeeAlso => {WeightedRationalMap,MultiprojectiveVariety,EmbeddedProjectiveVariety}}

document {Key => {Saturate, [projectiveVariety,Saturate]},
Headline => "whether to compute the multi-saturation of the ideal (intended for internal use only)",
Usage => "projectiveVariety(I,Saturate=>false)",
PARA{"Use this option only in the case you know that the ideal ",TT"I"," is already multi-saturated, otherwise nonsensical answers may result."},
SeeAlso => {projectiveVariety,[projectiveVariety,MinimalGenerators]}}

document {Key => {[projectiveVariety,MinimalGenerators]},
Headline => "whether to trim the ideal (intended for internal use only)",
Usage => "projectiveVariety(I,MinimalGenerators=>false)",
PARA{"Use this option only in the case you know that the ideal ",TT"I"," is already trimmed."},
SeeAlso => {projectiveVariety,[projectiveVariety,Saturate]}}

document {
Key => {projectiveVariety, (projectiveVariety,Ideal), (projectiveVariety,Ring), (projectiveVariety,Matrix), (projectiveVariety,RingElement)},
Headline => "the closed multi-projective subvariety defined by a multi-homogeneous ideal",
Usage => "projectiveVariety I",
Inputs => { "I" => Ideal => {"a homogeneous ideal in a polynomial ring ",TEX///$R$///," with the ",TEX///$\mathbb{Z}^n$///,"-grading where the degree of each variable is a standard basis vector, that is, ",TEX///$R$///," is the homogeneous coordinate ring of a product of ",TEX///$n$///," projective spaces ",TEX///$\mathbb{P}^{k_1}\times\mathbb{P}^{k_2}\times\cdots\times\mathbb{P}^{k_n}$///}},
Outputs => {MultiprojectiveVariety => {"the projective subvariety of ",TEX///$\mathbb{P}^{k_1}\times\mathbb{P}^{k_2}\times\cdots\times\mathbb{P}^{k_n}$///," defined by ",TEX///$I$///}},
PARA{"Equivalently, one can give as input the coordinate ring of the projective variety, that is, the quotient of ",TEX///$R$///," by (the multisaturation of) ",TEX///$I$///,"."},
PARA{"In the example, we take a complete intersection ",TEX///$X\subset\mathbb{P}^{2}\times\mathbb{P}^{3}\times\mathbb{P}^{1}$///," of two hypersurfaces of multidegrees ",TEX///$(2,1,0)$///," and ",TEX///$(1,0,1)$///,"."},
EXAMPLE {
"K = ZZ/333331;",
"R = K[x_0..x_2,y_0..y_3,z_0,z_1,Degrees=>{3:{1,0,0},4:{0,1,0},2:{0,0,1}}];",
"I = ideal(random({2,1,0},R),random({1,0,1},R))",
"X = projectiveVariety I",
"? X -- short description",
"describe X -- long description"},
PARA{"Below, we calculate the image of ",TEX///$X$///," via the Segre embedding of ",TEX///$\mathbb{P}^{2}\times\mathbb{P}^{3}\times\mathbb{P}^{1}$///," in ",TEX///$\mathbb{P}^{23}$///,"; thus we get a projective variety isomorphic to ",TEX///$X$///," and embedded in a single projective space ",TEX///$\mathbb{P}^{19}=<X>\subset\mathbb{P}^{23}$///,"."},
EXAMPLE {
"s = segreEmbedding X;",
"X' = image s",
"(dim X', codim X', degree X')",
"? X'"},
SeeAlso => {(segreEmbedding,MultiprojectiveVariety),(dim,MultiprojectiveVariety),(codim,MultiprojectiveVariety),(degree,MultiprojectiveVariety),(singularLocus,MultiprojectiveVariety),(point,MultiprojectiveVariety)}}

document {Key => {(projectiveVariety,List,Ring),(projectiveVariety,ZZ,Ring),symbol PP},
Headline => "product of projective spaces",
Usage => "projectiveVariety(n,K)
PP_K^n",
Inputs => {"n" => List => {"a list of non-negative integers ",TEX///$n=\{n_1,n_2,\ldots,n_r\}$///},"K" => Ring => {"a field"}},
Outputs => {MultiprojectiveVariety => {"the product of projective spaces ", TEX///$\mathbb{P}^{n_1}\times\mathbb{P}^{n_2}\times\cdots\times\mathbb{P}^{n_r}$///," over ",TEX///$K$///}},
EXAMPLE {"projectiveVariety({2,1,3},ZZ/33331);","PP_(ZZ/33331)^{2,1,3};","PP_QQ^{1,1,1,1};","PP_QQ^{};"},
SeeAlso => {((projectiveVariety,List,List,Ring))}}

document {Key => {(projectiveVariety,List,List,Ring),(projectiveVariety,ZZ,ZZ,Ring)},
Headline => "the Segre-Veronese variety",
Usage => "projectiveVariety(n,d,K)
PP_K^(n,d)",
Inputs => {
"n" => List => {"a list of ",TEX///$r$///," non-negative integers ",TEX///$n=\{n_1,n_2,\ldots,n_r\}$///},
"d" => List => {"a list of ",TEX///$r$///," degrees ",TEX///$d=\{d_1,d_2,\ldots,d_r\}$///},
"K" => Ring => {"a field"}},
Outputs => {MultiprojectiveVariety => {"the Segre-Veronese variety ", TEX///$\nu_{d_1}(\mathbb{P}^{n_1})\times\nu_{d_2}(\mathbb{P}^{n_2})\times\cdots\times\nu_{d_r}(\mathbb{P}^{n_r})$///," over ",TEX///$K$///}},
EXAMPLE {"X = projectiveVariety({2,1,3},{3,4,2},ZZ/33331);","X = PP_(ZZ/33331)^({2,1,3},{3,4,2});","parametrize X;"},
SeeAlso => {((projectiveVariety,List,Ring))}}

document {Key => {(dim,MultiprojectiveVariety)},
Headline => "the dimension of the variety",
Usage => "dim X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => {ZZ => {"the dimension of ", TEX///$X$///}},
EXAMPLE {"X = PP_QQ^({2,1},{1,3});","dim X"},
SeeAlso => {(codim,MultiprojectiveVariety)}}

document {Key => {(codim,MultiprojectiveVariety)},
Headline => "the codimension of the variety",
Usage => "codim X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => { ZZ => {"the codimension of ", TEX///$X$///}},
EXAMPLE {"X = PP_QQ^({2,1},{1,3});","codim X"},
SeeAlso => {(dim,MultiprojectiveVariety)}}

document {Key => {(ideal,MultiprojectiveVariety)},
Headline => "the defining ideal of the variety",
Usage => "ideal X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => {Ideal => {"the defining ideal of ", TEX///$X$///}},
EXAMPLE {"X = PP_QQ^({2,1},{1,3});","ideal X"},
SeeAlso => {(ring,MultiprojectiveVariety)}}

document {Key => {(ring,MultiprojectiveVariety)},
Headline => "the coordinate ring of the variety",
Usage => "ring X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => {Ring => {"the coordinate ring of ", TEX///$X$///}},
EXAMPLE {"X = PP_QQ^({2,1},{1,3});","ring X"},
SeeAlso => {(ideal,MultiprojectiveVariety),(coefficientRing,MultiprojectiveVariety)}}

document {Key => {(coefficientRing,MultiprojectiveVariety)},
Headline => "the coefficient ring of the variety",
Usage => "coefficientRing X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => {Ring => {"the coefficient ring of ", TEX///$X$///}},
EXAMPLE {"X = PP_QQ^({2,1},{1,3});","coefficientRing X"},
SeeAlso => {(ring,MultiprojectiveVariety),(symbol **,MultiprojectiveVariety,Ring)}}

document {Key => {(degree,MultiprojectiveVariety)},
Headline => "the degree of the variety",
Usage => "degree X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => { ZZ => {"the degree of the image of ", TEX///$X$///," via the Segre embedding of the ",TO2{(ambient,MultiprojectiveVariety),"ambient"}," of ",TEX///$X$///}},
EXAMPLE {"X = PP_QQ^({2,1},{1,3});","degree X"},
SeeAlso => {(multidegree,MultiprojectiveVariety),(segreEmbedding,MultiprojectiveVariety)}}

document {Key => {(hilbertPolynomial,EmbeddedProjectiveVariety)},
Headline => "the Hilbert polynomial of the variety",
Usage => "hilbertPolynomial X",
Inputs => {"X" => EmbeddedProjectiveVariety},
Outputs => {ProjectiveHilbertPolynomial => {"the Hilbert polynomial of ",TT"X"," (calculated as ",TO2{(hilbertPolynomial,Ideal),"hilbertPolynomial ideal"}," ",TT"X",")"}},
EXAMPLE {"X = PP_QQ^(2,3);","hilbertPolynomial X", "hilbertPolynomial(X,Projective=>false)"},
SeeAlso => {(hilbertPolynomial,Ideal)}}

document {Key => {projections,(projections,MultiprojectiveVariety)},
Headline => "projections of a multi-projective variety",
Usage => "projections X",
Inputs => {"X" => MultiprojectiveVariety => {"a subvariety of ",TEX///$\mathbb{P}^{k_1}\times\mathbb{P}^{k_2}\times\cdots\times\mathbb{P}^{k_n}$///}},
Outputs => {{"the list of the projections ", TEX///$X\to \mathbb{P}^{k_i}$///,", for ",TEX///$i=1,\ldots,n$///}},
PARA {"This function is intended for internal use. Use the ",TO projectionMaps," function instead."},
EXAMPLE {"X = projectiveVariety(ZZ/101[x_0..x_3]) ** projectiveVariety(ZZ/101[y_0..y_2]);","projections X"},
SeeAlso => {projectionMaps}}

document {Key => {projectionMaps,(projectionMaps,MultiprojectiveVariety)},
Headline => "projections of a multi-projective variety",
Usage => "projectionMaps X",
Inputs => {"X" => MultiprojectiveVariety => {"a subvariety of ",TEX///$\mathbb{P}^{k_1}\times\mathbb{P}^{k_2}\times\cdots\times\mathbb{P}^{k_n}$///}},
Outputs => {{"the list of the projections ", TEX///$X\to \mathbb{P}^{k_i}$///,", for ",TEX///$i=1,\ldots,n$///}},
EXAMPLE {"X = random({{1,1},{1,1}},0_(PP_(ZZ/101)^{3,1}));","p = projectionMaps X;","p_0","p_1"},
SeeAlso => {projections}}

document {Key => {(ambient,MultiprojectiveVariety)},
Headline => "the ambient multi-projective space of the variety",
Usage => "ambient X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => { MultiprojectiveVariety => {"the product of the projective spaces where ", TEX///$X$///," is embedded"}},
EXAMPLE {"X = PP_QQ^({1,1,1},{2,1,3});","ambient X;"}}

document {Key => {(multidegree,MultiprojectiveVariety)},
Headline => "the multidegree of the variety",
Usage => "multidegree X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => {{"the multi-degree of the defining ideal of ", TEX///$X$///}},
EXAMPLE {"X = random({{1,1},{2,1}},point PP_(ZZ/33331)^{2,2});","multidegree X"},
SeeAlso => {(degree,MultiprojectiveVariety),(multidegree,Ideal)}}

document {Key => {(segre,MultiprojectiveVariety)},
Headline => "the Segre embedding of the variety",
Usage => "segre X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => {{"the map returned by ",TO segre," ",TO2{(ring,MultiprojectiveVariety),"ring"}," ", TEX///$X$///}},
PARA {"This function is intended for internal use. Use the ",TO segreEmbedding," function instead."},
EXAMPLE {"X = PP_(ZZ/3331)^({2,1,1},{2,1,3});","segre X"},
SeeAlso => {(segreEmbedding,MultiprojectiveVariety),segre}}

document {Key => {segreEmbedding,(segreEmbedding,MultiprojectiveVariety)},
Headline => "the Segre embedding of the variety",
Usage => "segreEmbedding X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => {RationalMap => {"the Segre embedding of ",TT "X"," (calculated through ",TO segre," ",TO2{(ring,MultiprojectiveVariety),"ring"}," ", TEX///$X$///,")"}},
EXAMPLE {"X = PP_(ZZ/3331)^({2,1,1},{2,1,3});","segreEmbedding X"},
SeeAlso => {segre,(segre,RationalMap)}}

document {Key => {(point,MultiprojectiveVariety),(symbol |-, MultiprojectiveVariety)},
Headline => "pick a random rational point on a multi-projective variety",
Usage => "point X",
Inputs => {"X" => MultiprojectiveVariety => {"defined over a finite field"}},
Outputs => {MultiprojectiveVariety => {"a random rational point on ", TEX///$X$///}},
EXAMPLE {"K = ZZ/1000003;","X = PP_K^({1,1,2},{3,2,3});","p := point X","Y = random({2,1,2},X);","q = point Y", "assert(isSubset(p,X) and isSubset(q,Y))"},
PARA {"The list of homogeneous coordinates can be obtained with the operator ",TT"|-","."},
EXAMPLE {"|- p", "|- q"},
SeeAlso => {point,randomKRationalPoint}}

document {Key => {(singularLocus,MultiprojectiveVariety)},
Headline => "the singular locus of the variety",
Usage => "singularLocus X",
Inputs => {"X" => MultiprojectiveVariety => {"which is assumed to be equidimensional"}},
Outputs => { MultiprojectiveVariety => {"the singular locus of ", TEX///$X$///}},
EXAMPLE {"X = random({2,1},point PP_(ZZ/101)^{2,1});","singularLocus X","Y = X + random({1,1},0_X);","singularLocus Y"}}

document {Key => {(symbol ==,MultiprojectiveVariety,MultiprojectiveVariety)},
Headline => "equality of multi-projective varieties",
Usage => "X == Y",
Inputs => {
MultiprojectiveVariety => "X",
MultiprojectiveVariety => "Y"},
Outputs => {
Boolean => {"whether ",TT"X"," and ",TT"Y", " are the same variety"}},
EXAMPLE {
"R = ZZ/101[x_0,x_1,x_2,y_0,y_1,Degrees=>{3:{1,0},2:{0,1}}];",
"(I,J) = (ideal(y_0-26*y_1,x_0*y_1+36*x_1*y_1-40*x_2*y_1),ideal(x_0*y_1+36*x_1*y_1-40*x_2*y_1,x_2*y_0-26*x_2*y_1,x_1*y_0-26*x_1*y_1,x_0*y_0+27*x_1*y_1-30*x_2*y_1));",
"I == J",
"X = projectiveVariety I",
"Y = projectiveVariety J",
"X == Y"}}

document {Key => {(isSubset,MultiprojectiveVariety,MultiprojectiveVariety)},
Headline => "whether one variety is a subvariety of another",
Usage => "isSubset(X,Y)",
Inputs => {
MultiprojectiveVariety => "X",
MultiprojectiveVariety => "Y"},
Outputs => {
Boolean => {"whether ",TT"X"," is contained in ",TT"Y"}},
EXAMPLE lines ///Y = PP_(ZZ/33331)^(2,2);
X = point Y;
isSubset(X,Y)
isSubset(Y,X)///}

document {Key => {(symbol **,MultiprojectiveVariety,MultiprojectiveVariety)},
Headline => "product of two multi-projective varieties",
Usage => "X ** Y",
Inputs => {
MultiprojectiveVariety => "X",
MultiprojectiveVariety => "Y"},
Outputs => {
MultiprojectiveVariety => {"the product of ",TT"X"," and ",TT"Y"}},
EXAMPLE {"PP(ZZ/101);",
"X = projectiveVariety ideal(random({2,1},ring PP^{2,1}),random({1,1},ring PP^{2,1}));",
"Y = projectiveVariety ideal random({1,1,1},ring PP^{1,2,1});",
"X ** Y"},
SeeAlso => {fiberProduct,(symbol ^,MultiprojectiveVariety,ZZ),(∏,List)}}

document {Key => {∏,(∏,List)},
Headline => "product of multi-projective varieties",
Usage => "∏ {X,Y,Z,...}",
Inputs => {{ofClass List," ",TT"{X,Y,Z,...}"," of ",TO2{MultiprojectiveVariety,"multi-projective varieties"}}},
Outputs => {MultiprojectiveVariety => {"the product ",TEX///$X\times Y \times Z\times \cdots$///}},
EXAMPLE {"K = ZZ/33331;",
"X = PP_K^(2,2);",
"Y = PP_K^({1,1,1},{2,3,1});",
"Z = PP_K^(1,4);",
"∏ {X,Y,Z};",
"assert(oo == ∏ {X ** Y,Z} and ∏ {X ** Y,Z} == ∏ {X, Y ** Z})"},
SeeAlso => {(symbol **,MultiprojectiveVariety,MultiprojectiveVariety)}}

document {Key => {(symbol ^,MultiprojectiveVariety,ZZ)},
Headline => "power of a multi-projective variety",
Usage => "X^n",
Inputs => {"X" => MultiprojectiveVariety,"n" => ZZ},
Outputs => {MultiprojectiveVariety => {"the product of ",TEX///$n$///," copies of ", TEX///$X$///}},
EXAMPLE {"X = PP_(ZZ/33331)^(1,3);",
"X^2;",
"X^3;",
"X^5;",
"assert(X^3 == X^2 ** X)",
"assert(X^5 == X^3 ** X^2)"},
SeeAlso => {(symbol **,MultiprojectiveVariety,MultiprojectiveVariety)}}

document {Key => {(symbol *,MultiprojectiveVariety,MultiprojectiveVariety)},
Headline => "intersection of two multi-projective varieties",
Usage => "X * Y",
Inputs => {
MultiprojectiveVariety => "X",
MultiprojectiveVariety => "Y"},
Outputs => {
MultiprojectiveVariety => {"the intersection of ",TT"X"," and ",TT"Y",", that is, the projective variety defined by the sum of the corresponding ideals"}},
EXAMPLE {"O = 0_(PP_(ZZ/101)^{2,1});",
"X = random({2,1},O);",
"Y = random({1,1},O);",
"X * Y"},
SeeAlso => {(symbol +,MultiprojectiveVariety,MultiprojectiveVariety),(symbol +,Ideal,Ideal),(⋂,List)}}

document {Key => {⋂,(⋂,List)},
Headline => "intersection of multi-projective varieties",
Usage => "⋂ {X,Y,Z,...}",
Inputs => {{ofClass List," ",TT"{X,Y,Z,...}"," of ",TO2{MultiprojectiveVariety,"multi-projective varieties"}}},
Outputs => {MultiprojectiveVariety => {"the intersection ",TEX///$X\cap Y \cap Z\cap \cdots$///}},
EXAMPLE {"K = ZZ/33331;",
"p = point PP_K^({1,2},{1,1});",
"X = random({1,1},p);",
"Y = random({2,1},p);",
"Z = random({2,2},p);",
"⋂ {X,Y,Z}"},
SeeAlso => {(symbol *,MultiprojectiveVariety,MultiprojectiveVariety)}}

document {Key => {(symbol +,MultiprojectiveVariety,MultiprojectiveVariety)},
Headline => "union of two multi-projective varieties",
Usage => "X + Y",
Inputs => {
MultiprojectiveVariety => "X",
MultiprojectiveVariety => "Y"},
Outputs => {
MultiprojectiveVariety => {"the union of ",TT"X"," and ",TT"Y",", that is, the projective variety defined by the intersection of the corresponding ideals"}},
EXAMPLE {"O = 0_(PP_(ZZ/101)^{2,1});",
"X = random({2,1},O);",
"Y = random({1,1},O);",
"Z = X + Y;",
///assert(Z \ X == Y and Z \ Y == X)///},
SeeAlso => {(symbol \,MultiprojectiveVariety,MultiprojectiveVariety),(symbol *,MultiprojectiveVariety,MultiprojectiveVariety),(intersect,List),(⋃,List)}}

document {Key => {⋃,(⋃,List)},
Headline => "union of multi-projective varieties",
Usage => "⋃ {X,Y,Z,...}",
Inputs => {{ofClass List," ",TT"{X,Y,Z,...}"," of ",TO2{MultiprojectiveVariety,"multi-projective varieties"}}},
Outputs => {MultiprojectiveVariety => {"the union ",TEX///$X\cup Y \cup Z\cup \cdots$///}},
EXAMPLE {"K = ZZ/33331;",
"L = for i to 9 list point PP_K^({1,2,2},{1,1,3});",
"⋃ L",
"degree oo"},
SeeAlso => {(symbol +,MultiprojectiveVariety,MultiprojectiveVariety)}}

document {Key => {(symbol \,MultiprojectiveVariety,MultiprojectiveVariety)},
Headline => "difference of multi-projective varieties",
Usage => ///X \ Y///,
Inputs => {
MultiprojectiveVariety => "X",
MultiprojectiveVariety => "Y"},
Outputs => {
MultiprojectiveVariety => {"the variety defined by the colon ideal ",TT"ideal X : ideal Y"}},
EXAMPLE {"R = ZZ/101[x_0,x_1,x_2,y_0,y_1,Degrees=>{3:{1,0},2:{0,1}}];",
"X = projectiveVariety ideal(x_0^3*y_0+2*x_0^2*x_1*y_0+2*x_0*x_1^2*y_0+x_1^3*y_0+2*x_0^2*x_2*y_0+3*x_0*x_1*x_2*y_0+2*x_1^2*x_2*y_0+2*x_0*x_2^2*y_0+2*x_1*x_2^2*y_0+x_2^3*y_0+x_0^3*y_1+2*x_0^2*x_1*y_1+2*x_0*x_1^2*y_1+x_1^3*y_1+2*x_0^2*x_2*y_1+3*x_0*x_1*x_2*y_1+2*x_1^2*x_2*y_1+2*x_0*x_2^2*y_1+2*x_1*x_2^2*y_1+x_2^3*y_1);",
"Y = projectiveVariety ideal(x_0*y_0+x_1*y_0+x_2*y_0+x_0*y_1+x_1*y_1+x_2*y_1);",
///Z = X \ Y;///,
///assert(Z + Y == X and X \ Z == Y)///},
SeeAlso => {(symbol \\,MultiprojectiveVariety,MultiprojectiveVariety),(symbol +,MultiprojectiveVariety,MultiprojectiveVariety),(quotient,Ideal,Ideal)}}

document {Key => {(symbol \\,MultiprojectiveVariety,MultiprojectiveVariety)},
Headline => "difference of multi-projective varieties",
Usage => ///X \\ Y///,
Inputs => {
MultiprojectiveVariety => "X",
MultiprojectiveVariety => "Y"},
Outputs => {
MultiprojectiveVariety => {"the variety defined by the saturation ideal ",TT"saturate(ideal X,ideal Y)"}},
EXAMPLE {"R = ZZ/101[x_0,x_1,x_2,y_0,y_1,Degrees=>{3:{1,0},2:{0,1}}];",
"X = projectiveVariety ideal(x_0^3*y_0^2+2*x_0^2*x_1*y_0^2+2*x_0*x_1^2*y_0^2+x_1^3*y_0^2+2*x_0^2*x_2*y_0^2+3*x_0*x_1*x_2*y_0^2+2*x_1^2*x_2*y_0^2+2*x_0*x_2^2*y_0^2+2*x_1*x_2^2*y_0^2+x_2^3*y_0^2+2*x_0^3*y_0*y_1+4*x_0^2*x_1*y_0*y_1+4*x_0*x_1^2*y_0*y_1+2*x_1^3*y_0*y_1+4*x_0^2*x_2*y_0*y_1+6*x_0*x_1*x_2*y_0*y_1+4*x_1^2*x_2*y_0*y_1+4*x_0*x_2^2*y_0*y_1+4*x_1*x_2^2*y_0*y_1+2*x_2^3*y_0*y_1+x_0^3*y_1^2+2*x_0^2*x_1*y_1^2+2*x_0*x_1^2*y_1^2+x_1^3*y_1^2+2*x_0^2*x_2*y_1^2+3*x_0*x_1*x_2*y_1^2+2*x_1^2*x_2*y_1^2+2*x_0*x_2^2*y_1^2+2*x_1*x_2^2*y_1^2+x_2^3*y_1^2);",
"Y = projectiveVariety ideal(x_0*y_0+x_1*y_0+x_2*y_0+x_0*y_1+x_1*y_1+x_2*y_1);",
///Z = X \\ Y;///,
///assert(Z == (X \ Y) \ Y)///},
SeeAlso => {(symbol \,MultiprojectiveVariety,MultiprojectiveVariety),(symbol +,MultiprojectiveVariety,MultiprojectiveVariety),(quotient,Ideal,Ideal)}}

document {Key => {(support,MultiprojectiveVariety)},
Headline => "support of a multi-projective variety",
Usage => "support X",
Inputs => {MultiprojectiveVariety => "X"},
Outputs => {MultiprojectiveVariety => {"the support of ",TT"X",", that is, the projective variety defined by the ",TO2{(radical,Ideal),"radical"}," of the defining ",TO2{(ideal,MultiprojectiveVariety),"ideal"}," of ",TT"X"}},
EXAMPLE {"K = ZZ/65521;",
"X = 2 * PP_K^(1,3);",
"degree X, sectionalGenus X",
"X' = support X;",
"degree X', sectionalGenus X'",
///assert(X \ X' == X')///},
SeeAlso => {(decompose,MultiprojectiveVariety),(radical,Ideal)}}

document {Key => {(top,MultiprojectiveVariety)},
Headline => "union of the top dimensional components of a multi-projective variety",
Usage => "top X",
Inputs => {MultiprojectiveVariety => "X"},
Outputs => {MultiprojectiveVariety => {"the union of the top dimensional components of ",TT"X"}},
EXAMPLE {"K = ZZ/65521;",
"X = (linearSpan {point PP_K^4,point PP_K^4}) + (point PP_K^4);",
"top X",
///assert(top top X === top X)///},
SeeAlso => {(decompose,MultiprojectiveVariety),(top,Ideal)}}

document {Key => {fiberProduct,(fiberProduct,LegacyRationalMap,LegacyRationalMap)},
Headline => "fiber product of multi-projective varieties",
Usage => "fiberProduct(phi,psi)",
Inputs => {
"phi" => {"a ",TO2{LegacyRationalMap,"morphism"}," ",TEX///$X\to Z$///," (that is, ",ofClass LegacyRationalMap," that is everywhere defined)"},
"psi" => {"another ",TO2{LegacyRationalMap,"morphism"}," ",TEX///$Y\to Z$///,", with the same target ",TEX///$Z$///}},
Outputs => {
MultiprojectiveVariety => {"the fiber product ",TEX///$X\times_{Z} Y$///}},
PARA {"The natural morphisms ",TEX///$X\times_{Z} Y\to X$///," and ",TEX///$X\times_{Z} Y\to Y$///," can be easily obtained using ",TO projections," and ",TO rationalMap,"."},
PARA {"As an example, we calculate the fiber product of the blowing up ",TEX///$\phi:Bl_{C}(\mathbb{P}^3)\to\mathbb{P}^3$///," of ",TEX///$\mathbb{P}^3$///," along a twisted cubic curve ",TEX///$C\subset\mathbb{P}^3$///," and the inclusion ",TEX///$\psi:L\to \mathbb{P}^3$///," of a secant line ",TEX///$L\subset\mathbb{P}^3$///," to ",TEX///$C$///,"."},
EXAMPLE {
"ringP3 = ZZ/33331[a..d]; C = ideal(c^2-b*d,b*c-a*d,b^2-a*c), L = ideal(b+c+d,a-d)",
"phi = first graph legacyRationalMap C;",
"psi = parametrize L;",
"F = fiberProduct(phi,psi);",
"describe F",
"p = projections F;",
"-- first natural morphism
phi' = check rationalMap({p_0,p_1},projectiveVariety source phi);",
"-- second natural morphism
psi' = check rationalMap({p_2},projectiveVariety source psi);",
"assert(phi' * phi == psi' * psi)"},
SeeAlso => {(symbol **,MultiprojectiveVariety,MultiprojectiveVariety),(symbol ^**,RationalMap,MultiprojectiveVariety)}}

document {
Key => {(euler,MultiprojectiveVariety)},
Headline => "topological Euler characteristic of a (smooth) multi-projective variety",
Usage => "euler X
euler(X,Verify=>b)",
Inputs => {
MultiprojectiveVariety => "X" => {"which is assumed to be smooth, and ",TT"b"," is a ",TO2{Boolean,"boolean value"},", that is, ",TT"true"," or ",TT"false"," (the default value is ",TT"true",")"}},
Outputs => {
ZZ => {"the topological Euler characteristics of the variety ",TT"X",", generally calculated as ",TO EulerCharacteristic,TT"(ideal X,Certify=>b)"}},
EXAMPLE {
"X = PP_QQ^(2,2); -- Veronese surface",
"euler X",
"X4 = X^4;",
"euler X4"},
SeeAlso => {EulerCharacteristic,(euler,ProjectiveVariety)}}

document {Key => {RationalMap},
Headline => "the class of all multi-rational maps",
PARA {"A ",EM"multi-rational map"," is a rational map between ",TO2{MultiprojectiveVariety,"multi-projective varieties"},", ",TEX///$$\Phi:X\subseteq \mathbb{P}^{r_1}\times\mathbb{P}^{r_2}\times\cdots\times\mathbb{P}^{r_n}\dashrightarrow Y \subseteq \mathbb{P}^{s_1}\times\mathbb{P}^{s_2}\times\cdots\times\mathbb{P}^{s_m} .$$///,"Thus, it can be represented by an ",TO2{List,"ordered list"}," of ",TO2{LegacyRationalMap,"rational maps"},TEX///$$\Phi_i = (\Phi:X\dashrightarrow Y)\circ(pr_i:Y\to Y_i\subseteq\mathbb{P}^{s_i}) ,$$///,"for ",TEX///$i=1,\ldots,m$///,". The maps ",TEX///$\Phi_i:X\dashrightarrow Y_i\subseteq\mathbb{P}^{s_i}$///,", since the target ",TEX///$Y_i$///," is a standard projective variety, are implemented internally with the class ",TO LegacyRationalMap," of the package ",TO Cremona," (more properly, when ",TEX///$n>1$///," the class of such maps is called ",TT "LegacyMultihomogeneousRationalMap","); they are returned by ",TO2{(factor,RationalMap),"factor"},", but usually one does not need to handle them directly."},
PARA {"The most convenient way to define a multi-rational map is to apply the hom-set ",TO2{(Hom,MultiprojectiveVariety,MultiprojectiveVariety),"Hom(X,Y)"}," to the list of the defining forms (see ",TO2{(symbol SPACE,RAT,List),"defining a multi-rational map with Hom"},")."},
PARA {"The basic constructor for the class of multi-rational maps is ",TO rationalMap," (see also ",TO "shortcuts","). It takes as input the list of maps ",TEX///$\{\Phi_1:X\dashrightarrow Y_1,\ldots,\Phi_m:X\dashrightarrow Y_m\}$///,", together with the variety ",TEX///$Y$///,", and returns the map ",TEX///$\Phi:X\dashrightarrow Y$///,"."},
Subnodes => {TO rationalMap,TO [rationalMap,Dominant]}}

document {Key => {WeightedRationalMap},
Headline => "the class of all weighted-rational maps",
PARA {"A ",EM"weighted-rational map"," is a rational map between ",TO2{WeightedProjectiveVariety,"weighted-projective varieties"},". It can be defined just like (multi-)rational maps, for instance using ",TO2{(Hom,MultiprojectiveVariety,MultiprojectiveVariety),"Hom"},"."},
EXAMPLE {
"K = ZZ/65521;",
"X = PP_K(1,1,3);",
"Y = PP_K(4,5);",
"F = (Hom(X,Y)) {random(4,ring X),random(5,ring X)}"},
PARA {"The functions ",TO legacyRationalMap," (from the package ",TO Cremona,") and ",TO rationalMap," can also be used. Note that ",TO legacyRationalMap," returns a ",TO2{LegacyRationalMap,"legacy"}," type of rational map: you can always apply ",TO rationalMap," to its output, and convert back to the legacy type using ",TO toLegacyRationalMap,"."},
EXAMPLE {
"f = legacyRationalMap(ring X,ring Y,{random(4,ring X),random(5,ring X)})",
"rationalMap f"},
Caveat => {"This class is currently experimental and under development."},
SeeAlso => {WeightedProjectiveVariety,RationalMap}}

document {
Key => {rationalMap, (rationalMap,List,MultiprojectiveVariety), (rationalMap,List)},
Headline => "the multi-rational map defined by a list of rational maps",
Usage => "rationalMap Phi
rationalMap(Phi,Y)",
Inputs => { "Phi" => {ofClass List," of ",TO2{LegacyRationalMap,"legacy rational maps"},", ",TEX///$\{\Phi_1:X\dashrightarrow Y_1\subseteq\mathbb{P}^{s_1},\ldots,\Phi_m:X\dashrightarrow Y_m\subseteq\mathbb{P}^{s_m}\}$///,", all having the same ",TO2{(source,LegacyRationalMap),"source"}," ",TEX///$X\subseteq \mathbb{P}^{r_1}\times\mathbb{P}^{r_2}\times\cdots\times\mathbb{P}^{r_n}$///," (each map can also be replaced by a representative of it, such as a list of forms, a ",TO2{Matrix,"row matrix"},", or a ",TO2{RingMap,"ring map"},")"},
"Y" => {ofClass MultiprojectiveVariety," ",TEX///$Y \subseteq \mathbb{P}^{s_1}\times\mathbb{P}^{s_2}\times\cdots\times\mathbb{P}^{s_m}$///," (if omitted, then the ",TO2{(symbol **,MultiprojectiveVariety,MultiprojectiveVariety),"product"}," ",TEX///$Y_1\times\cdots \times Y_m$///," is taken)"}},
Outputs => {RationalMap => {"the unique rational map ",TEX///$\Phi:X\subseteq \mathbb{P}^{r_1}\times\mathbb{P}^{r_2}\times\cdots\times\mathbb{P}^{r_n}\dashrightarrow Y \subseteq \mathbb{P}^{s_1}\times\mathbb{P}^{s_2}\times\cdots\times\mathbb{P}^{s_m}$///," such that ",TEX///$pr_i\circ\Phi = \Phi_i$///,", where ",TEX///$pr_i:Y\subseteq \mathbb{P}^{s_1}\times\mathbb{P}^{s_2}\times\cdots\times\mathbb{P}^{s_m} \to Y_i\subseteq \mathbb{P}^{s_i}$///," denotes the i-th projection"}},
PARA {"This is the basic constructor for the class ",TO RationalMap,". It is mainly useful when the maps ",TEX///$\Phi_i$///," are already available as ",TO2{LegacyRationalMap,"legacy rational maps"},", for instance because they have been obtained using the package ",TO Cremona,". Otherwise, it is usually more convenient to use ",TO2{(Hom,MultiprojectiveVariety,MultiprojectiveVariety),"Hom"},", which takes as input directly the defining forms (see ",TO2{(symbol SPACE,RAT,List),"defining a multi-rational map with Hom"},"), or one of the ",TO2{"shortcuts","shortcuts"},"."},
EXAMPLE {
"R = ring PP_(ZZ/65521)^{2,1};",
"f = legacyRationalMap for i to 3 list random({1,1},R);",
"g = legacyRationalMap(for i to 4 list random({0,1},R),Dominant=>true);",
"h = legacyRationalMap for i to 2 list random({1,0},R);",
"Phi = rationalMap {f,g,h}",
"describe Phi -- long description",
"? Phi -- short description",
"X = projectiveVariety R;",
"Phi;",
"Y = target Phi;",
"Phi;",
"Z = (image rationalMap {f,g}) ** target h;",
"Psi = rationalMap({f,g,h},Z)",
"assert(image Psi == image Phi)"},
PARA {"The same map can be obtained with ",TO2{(Hom,MultiprojectiveVariety,MultiprojectiveVariety),"Hom"},", by passing directly the defining forms:"},
EXAMPLE {
"Phi' = (Hom(X,Y)) {entries f,entries g,entries h}",
"assert(Phi' == Phi)"},
SeeAlso => {(symbol SPACE,RAT,List),[rationalMap,Dominant],"shortcuts",(factor,RationalMap),toLegacyRationalMap,(graph,RationalMap),(image,RationalMap),(baseLocus,RationalMap),(inverse,RationalMap)},
Caveat => {"Be careful when you pass the target ",TT"Y"," as input, because it must be compatible with the maps but for efficiency reasons a full check is not done automatically. See ",TO (check,RationalMap),"."}}

document {
Key => {[rationalMap,Dominant],(rationalMap,RationalMap)},
Headline => "replace the target of a multi-rational map with its image",
Usage => "rationalMap(...,Dominant=>true)
rationalMap(Phi,Dominant=>true)",
PARA{"With ",TT"Dominant=>true"," (or ",TT"Dominant=>infinity","), the target of the map returned by ",TO rationalMap," is replaced by the image of the map. Other accepted values are an integer ",TT"d"," (the image is then computed using only equations of degree at most ",TT"d","), ",ofClass Ideal,", or ",ofClass MultiprojectiveVariety," (which is then taken as the target, and must contain the image)."},
PARA{"If ",TT"Phi"," is ",ofClass RationalMap,", then ",TT"rationalMap Phi"," returns the same map with the ambient space of the target of ",TT"Phi"," as target, while ",TT"rationalMap(Phi,Dominant=>true)"," returns the map onto its image."},
EXAMPLE {
"Phi = rationalMap PP_(ZZ/65521)^(1,4)",
"Psi = rationalMap(Phi,Dominant=>true)",
"assert(target Psi == image Phi)"},
SeeAlso => {rationalMap,(image,RationalMap),(rationalMap,RationalMap,MultiprojectiveVariety)}}

document {
Key => {(check,RationalMap)},
Headline => "check that a multi-rational map is well-defined",
Usage => "check Phi",
Inputs => {RationalMap},
Outputs => {RationalMap => {"the same object passed as input, but an error is thrown if the target of the map is not compatible."}},
EXAMPLE {
"f = legacyRationalMap ideal PP_(ZZ/65521)^(1,4);",
"Phi = rationalMap {f}",
"check Phi",
"Y = image Phi",
"Psi = rationalMap({f},Y)",
"check Psi",
"p = point Y;",
"Eta = rationalMap({f},p);",
"stopIfError = false;",
"check Eta"},
SeeAlso => (isWellDefined,RationalMap)}

document {
Key => {(isWellDefined,RationalMap)},
Headline => "whether a multi-rational map is well-defined",
Usage => "isWellDefined Phi",
Inputs => {RationalMap},
Outputs => {Boolean => {"whether ",TT"Phi"," is a well-defined map"}},
EXAMPLE {
"f = legacyRationalMap ideal PP_(ZZ/65521)^(1,4);",
"Phi = rationalMap {f}",
"isWellDefined Phi",
"Y = image Phi",
"Psi = rationalMap({f},Y)",
"isWellDefined Psi",
"p = point Y;",
"Eta = rationalMap({f},p);",
"isWellDefined Eta"},
SeeAlso => (check,RationalMap)}

document {
Key => {(target,RationalMap)},
Headline => "the target for a multi-rational map",
Usage => "target Phi",
Inputs => {
RationalMap => "Phi"},
Outputs => {
MultiprojectiveVariety => {"the target of ",TT"Phi"}},
PARA{"Note that, instead, the ",TO2{(target,LegacyRationalMap),"target"}," of a legacy ",TO2{LegacyRationalMap,"rational map"}," is the coordinate ring of the target variety (this is done mainly for efficiency reasons)."},
SeeAlso => {(source,RationalMap),(entries,RationalMap)}}

document {
Key => {(source,RationalMap)},
Headline => "the source for a multi-rational map",
Usage => "source Phi",
Inputs => {
RationalMap => "Phi"},
Outputs => {
MultiprojectiveVariety => {"the source of ",TT"Phi"}},
PARA{"Note that, instead, the ",TO2{(source,LegacyRationalMap),"source"}," of a legacy ",TO2{LegacyRationalMap,"rational map"}," is the coordinate ring of the source variety (this is done mainly for efficiency reasons)."},
SeeAlso => {(target,RationalMap),(entries,RationalMap)}}

document {
Key => {(entries,RationalMap)},
Headline => "list the defining polynomials of a rational map",
Usage => "entries Phi",
Inputs => {"Phi" => RationalMap},
Outputs => {List => {"a doubly nested list of the defining polynomials of the map ",TT "Phi"}},
EXAMPLE {"Phi = inverse first graph segreEmbedding PP_(ZZ/13)^{1,2,1};",
"entries Phi"},
SeeAlso => {(source,RationalMap),(target,RationalMap),(entries,LegacyRationalMap)}}

document {
Key => {(factor,RationalMap)},
Headline => "the list of rational maps defining a multi-rational map",
Usage => "factor Phi",
Inputs => {RationalMap => "Phi"},
Outputs => {{"the ",TO2{List,"list"}," of ",TO2{LegacyRationalMap,"legacy rational maps"}," defining ",TT"Phi"}},
PARA {"This function is intended for internal use. Use the ",TO2{(projectionMaps,RationalMap),"projectionMaps"}," function instead."},
EXAMPLE lines ///ZZ/33331[t_0..t_2,u_0..u_1,Degrees=>{3:{1,0},2:{0,1}}];
f0 = legacyRationalMap {t_0,t_1,t_2}
f1 = legacyRationalMap {u_0,u_1}
f2 = legacyRationalMap {t_0*u_1,t_1*u_0}
Phi = rationalMap {f0,f1,f2};
assert(factor Phi === {f0,f1,f2})///,
SeeAlso => {(target,RationalMap),(source,RationalMap),(projectionMaps,RationalMap)}}

document {
Key => {(projectionMaps,RationalMap)},
Headline => "get the compositions of the multi-rational map with the projections of the target",
Usage => "projectionMaps Phi",
Inputs => {RationalMap => "Phi"},
Outputs => {{"the ",TO2{List,"list"}," of ",TO2{RationalMap,"rational maps"}," obtained by composing the map with the ",TO2{projectionMaps,"projections"}," of the target"}},
EXAMPLE {"Phi = inverse first graph rationalMap PP_(ZZ/33331)^(1,4);", "p = projectionMaps Phi;", "p_0", "p_1"},
SeeAlso => {(factor,RationalMap)}}

document {
Key => {(coefficientRing,RationalMap)},
Headline => "the coefficient ring of a multi-rational map",
Usage => "coefficientRing Phi",
Inputs => {RationalMap => "Phi"},
Outputs => {Ring => {"the coefficient ring of ",TT"Phi"}},
SeeAlso => {(coefficientRing,MultiprojectiveVariety),(symbol **,RationalMap,Ring)}}

document {
Key => {(image,RationalMap)},
Headline => "image of a multi-rational map",
Usage => "image Phi",
Inputs => {RationalMap => "Phi"},
Outputs => {MultiprojectiveVariety => {"the (closure of the) image of ",TT"Phi"}},
PARA{"Note that, instead, the ",TO2{(image,LegacyRationalMap),"image"}," of a legacy ",TO2{LegacyRationalMap,"rational map"}," is the defining ideal of the image (this is done mainly for efficiency reasons)."},
EXAMPLE {
"ZZ/65521[x_0..x_4];",
"f = legacyRationalMap {x_2^2-x_1*x_3, x_1*x_2-x_0*x_3, x_1^2-x_0*x_2, x_0*x_4, x_1*x_4, x_2*x_4, x_3*x_4, x_4^2};",
"g = legacyRationalMap {-x_3^2+x_2*x_4, 2*x_2*x_3-2*x_1*x_4, -3*x_2^2+2*x_1*x_3+x_0*x_4, 2*x_1*x_2-2*x_0*x_3, -x_1^2+x_0*x_2};",
"Phi = rationalMap {f,g};",
"Z = image Phi;",
"dim Z, degree Z, degrees Z"},
PARA {"Alternatively, the calculation can be performed using the Segre embedding as follows:"},
EXAMPLE {
"Z' = projectiveVariety (map segre target Phi) image(segre Phi,\"F4\");",
"assert(Z == Z')"},
SeeAlso => {(symbol SPACE,RationalMap,MultiprojectiveVariety),(image,LegacyRationalMap),(segre,RationalMap)}}

document {
Key => {(symbol SPACE,RationalMap,MultiprojectiveVariety),(symbol SPACE,LegacyRationalMap,MultiprojectiveVariety)},
Headline => "direct image via a multi-rational map",
Usage => "Phi X",
Inputs => {RationalMap => "Phi", MultiprojectiveVariety => "X" => {"a subvariety of the ",TO2{(source,RationalMap),"source"}," of ",TT "Phi"}},
Outputs => {MultiprojectiveVariety => {"the (closure of the) direct image of ", TT"X", " via ",TT"Phi"}},
EXAMPLE {
"ZZ/65521[x_0..x_4];",
"f = last graph legacyRationalMap {x_2^2-x_1*x_3, x_1*x_2-x_0*x_3, x_1^2-x_0*x_2, x_0*x_4, x_1*x_4, x_2*x_4, x_3*x_4, x_4^2};",
"Phi = rationalMap {f,f};",
"Z = source Phi;",
"Phi Z;",
"dim oo, degree oo, degrees oo",
"Phi (point Z + point Z + point Z)",
"dim oo, degree oo, degrees oo"},
SeeAlso => {(image,RationalMap), (symbol ^*, RationalMap), (symbol SPACE,LegacyRationalMap,Ideal)}}

document {
Key => {(symbol ^**,RationalMap,MultiprojectiveVariety), (symbol ^**,LegacyRationalMap,EmbeddedProjectiveVariety), (symbol ^*,RationalMap)},
Headline => "inverse image via a multi-rational map",
Usage => "Phi^** Y
Phi^* Y",
Inputs => {
RationalMap => "Phi",
MultiprojectiveVariety => "Y" => {"a subvariety of the ambient multi-projective space of the ",TO2{(target,RationalMap),"target"}," of ",TT "Phi"}},
Outputs => {
MultiprojectiveVariety => {"the (closure of the) inverse image of ", TT"Y", " via ",TT"Phi"}},
EXAMPLE {
"ZZ/300007[x_0..x_3], f = legacyRationalMap {x_2^2-x_1*x_3, x_1*x_2-x_0*x_3, x_1^2-x_0*x_2}, g = legacyRationalMap {x_1^2-x_0*x_2, x_0*x_3, x_1*x_3, x_2*x_3, x_3^2};",
"Phi = last graph rationalMap {f,g};",
"Y = projectiveVariety ideal(random({1,1},ring target Phi), random({1,1},ring target Phi));",
"X = Phi^* Y;",
"dim X, degree X, degrees X"},
SeeAlso => {(symbol SPACE,RationalMap,MultiprojectiveVariety),(symbol ^*,LegacyRationalMap),(symbol ||,RationalMap,MultiprojectiveVariety)}}

document {Key => {(segre,RationalMap)},
Headline => "the composition of a multi-rational map with the Segre embedding of the target",
Usage => "segre Phi",
Inputs => {"Phi" => RationalMap},
Outputs => {LegacyRationalMap => {"the composition of the multi-rational map ",TT"Phi"," with the ",TO2{(segreEmbedding,MultiprojectiveVariety),"Segre embedding"}," of the ",TO2{(target,RationalMap),"target"}," of ",TT"Phi"}},
EXAMPLE {"ZZ/65521[x_0..x_4];",
"f = legacyRationalMap({x_3^2-x_2*x_4,x_2*x_3-x_1*x_4,x_1*x_3-x_0*x_4,x_2^2-x_0*x_4,x_1*x_2-x_0*x_3,x_1^2-x_0*x_2},Dominant=>true);",
"g = legacyRationalMap {x_3^2-x_2*x_4,x_2*x_3-x_1*x_4,x_1*x_3-x_0*x_4,x_2^2-x_0*x_4,x_1*x_2-x_0*x_3};",
"h = legacyRationalMap {-x_3^2+x_2*x_4,2*x_2*x_3-2*x_1*x_4,-3*x_2^2+2*x_1*x_3+x_0*x_4, 2*x_1*x_2-2*x_0*x_3,-x_1^2+x_0*x_2};",
"Phi = rationalMap {f,g,h};",
"segre Phi;",
"describe segre Phi"},
SeeAlso => {(segreEmbedding,MultiprojectiveVariety)}}

document {Key => {(parametrize,MultiprojectiveVariety)},
Headline => "try to get a parametrization of a multi-projective variety",
Usage => "parametrize X",
Inputs => {"X" => MultiprojectiveVariety => {"a rational ",TEX///$k$///,"-dimensional subvariety of ",TEX///$\mathbb{P}^{r_1}\times\cdots\times\mathbb{P}^{r_n}$///}},
Outputs => {RationalMap => {"a birational map from ",TEX///$\mathbb{P}^k$///," to ",TEX///$X$///," (or an error if it fails)"}},
PARA{"Currently, this function works in particular for linear varieties, quadrics, varieties of minimal degree, Grassmannians, Severi varieties, del Pezzo varieties of degree 5 and dimension 4, 5, or 6, complete intersections of two quadrics, and some types of Fano fourfolds."},
EXAMPLE {"K = ZZ/65521;",
"X = PP_K^{2,4,1,3};",
"f = parametrize X;",
"Y = random({{1,0,0,0},{0,1,0,0},{0,1,0,0},{0,0,0,1}},0_X);",
"g = parametrize Y;",
"Z = random({{1,1,0,0},{0,1,0,0},{0,0,1,0},{0,0,0,1},{0,0,0,1}},0_X);",
"h = parametrize Z;",
"describe h",
"describe inverse h",
"A = matrix pack(5,for i to 24 list random(1,ring PP_K^8)), A = A - transpose A;",
"W = projectiveVariety pfaffians(4,A);",
"parametrize W",
"parametrize (W ** (point W))"},
SeeAlso => {(inverse,RationalMap),(symbol ===>,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety)}}

document {
Key => {(graph,RationalMap)},
Headline => "the graph of a multi-rational map",
Usage => "graph Phi",
Inputs => {
RationalMap => "Phi"},
Outputs => {
RationalMap => {"the first projection from the graph of ",TT"Phi"},
RationalMap => {"the second projection from the graph of ",TT"Phi"}},
PARA{"The equalities ",TT"(first graph Phi) * Phi == last graph Phi"," and ",TT"(first graph Phi)^-1 * (last graph Phi) == Phi"," are always satisfied."},
EXAMPLE {
"Phi = rationalMap(PP_(ZZ/333331)^(1,4),Dominant=>true)",
"(Phi1,Phi2) = graph Phi",
"Phi1;",
"Phi2;",
"(Phi21,Phi22) = graph Phi2",
"Phi21;",
"Phi22;",
"(Phi211,Phi212) = graph Phi21",
"Phi211;",
"Phi212;",
"assert(
source Phi1 == source Phi2 and target Phi1 == source Phi and target Phi2 == target Phi and
source Phi21 == source Phi22 and target Phi21 == source Phi2 and target Phi22 == target Phi2 and
source Phi211 == source Phi212 and target Phi211 == source Phi21 and target Phi212 == target Phi21)",
"assert(Phi1 * Phi == Phi2 and Phi21 * Phi2 == Phi22 and Phi211 * Phi21 == Phi212)"},
SeeAlso => {(graph,LegacyRationalMap),(symbol *,RationalMap,RationalMap),(symbol ==,RationalMap,RationalMap),(inverse,RationalMap)}}

document {
Key => {(symbol *,RationalMap,RationalMap),(compose,RationalMap,RationalMap),(symbol *,LegacyRationalMap,RationalMap),(symbol *,RationalMap,LegacyRationalMap),(symbol ^,RationalMap,ZZ)},
Headline => "composition of multi-rational maps",
Usage => "Phi * Psi
compose(Phi,Psi)",
Inputs => {
RationalMap => "Phi" => { TEX///$X \dashrightarrow Y$///},
RationalMap => "Psi" => { TEX///$Y \dashrightarrow Z$///}},
Outputs => {
RationalMap => { TEX///$X \dashrightarrow Z$///, ", the composition of ",TT"Phi"," and ",TT"Psi"}},
EXAMPLE {
"ZZ/65521[x_0..x_4];",
"Psi = last graph rationalMap(projectiveVariety ideal(x_4,x_2^2-x_1*x_3,x_1*x_2-x_0*x_3,x_1^2-x_0*x_2),Dominant=>true);",
"Phi = first graph Psi;",
"Eta = Phi * Psi;",
"assert(Eta == last graph Psi);"},
SeeAlso => {(symbol *,LegacyRationalMap,LegacyRationalMap)}}

document {
Key => {(symbol ==,RationalMap,RationalMap),(symbol ==,LegacyRationalMap,RationalMap),(symbol ==,RationalMap,LegacyRationalMap),(symbol ==,RationalMap,ZZ),(symbol ==,ZZ,RationalMap)},
Headline => "equality of multi-rational maps",
Usage => "Phi == Psi",
Inputs => {
RationalMap => "Phi",
RationalMap => "Psi"},
Outputs => {
Boolean => {"whether ",TT"Phi"," and ",TT"Psi", " are the same multi-rational map"}},
SeeAlso => {(symbol ==,LegacyRationalMap,LegacyRationalMap),(symbol <==>,RationalMap,RationalMap)}}

document {
Key => {(symbol <==>,RationalMap,RationalMap)},
Headline => "equality of multi-rational maps with checks on internal data",
Usage => "Phi <==> Psi",
Inputs => {
RationalMap => "Phi",
RationalMap => "Psi"},
Outputs => {
Boolean => {"whether ",TT"Phi"," and ",TT"Psi", " are the same multi-rational map, by throwing an error if an inconsistency of the internal data is detected."}},
PARA{"For example, if you have calculated the degree of the two maps before, it will be checked that it is the same for both."},
SeeAlso => {(symbol ==,RationalMap,RationalMap)}}

document {
Key => {(multidegree,ZZ,RationalMap)},
Headline => "i-th projective degree of a multi-rational map using a probabilistic approach",
Usage => "multidegree(i,Phi)",
Inputs => {ZZ => "i", RationalMap => "Phi"},
Outputs => {
ZZ => {"the ",TEX///$i$///,"-th projective degree of ",TT"Phi"}},
PARA{"This is calculated by means of the inverse image of an appropriate random subvariety of the target."},
EXAMPLE {
"Phi = last graph rationalMap PP_(ZZ/300007)^(1,4);",
"for i in {4,3,2,1,0} list multidegree(i,Phi)",
"assert(oo == multidegree Phi)"},
SeeAlso => {(multidegree,RationalMap),(projectiveDegrees,LegacyRationalMap),(degree,RationalMap,Option),(symbol ^*,RationalMap)},
References => {"ArXiv preprint: ",HREF{"https://arxiv.org/abs/2101.04503","Computations with rational maps between multi-projective varieties"},"."}}

document {
Key => {(multidegree,RationalMap),(projectiveDegrees,RationalMap)},
Headline => "projective degrees of a multi-rational map",
Usage => "multidegree Phi",
Inputs => {
RationalMap => "Phi"},
Outputs => {
List => {"the list of projective degrees of ",TT"Phi"}},
PARA{"This calculates the ",TO2{(multidegree,MultiprojectiveVariety),"multidegree"}," of the ",TO2{(graph,RationalMap),"graph"}," and converts it to the list of projective degrees."},
EXAMPLE {
"ZZ/300007[x_0..x_3], f = legacyRationalMap {x_2^2-x_1*x_3, x_1*x_2-x_0*x_3, x_1^2-x_0*x_2}, g = legacyRationalMap {x_1^2-x_0*x_2, x_0*x_3, x_1*x_3, x_2*x_3, x_3^2};",
"Phi = last graph rationalMap {f,g};",
"multidegree Phi",
"(degree source Phi,degree image Phi)"},
SeeAlso => {(multidegree,ZZ,RationalMap),(multidegree,LegacyRationalMap),(degree,RationalMap),(projectiveDegrees,LegacyRationalMap)},
References => {"ArXiv preprint: ",HREF{"https://arxiv.org/abs/2101.04503","Computations with rational maps between multi-projective varieties"},"."}}

document {
Key => {(degree,RationalMap,Option)},
Headline => "degree of a multi-rational map using a probabilistic approach",
Usage => "degree(Phi,Strategy=>\"random point\")
degree(Phi,Strategy=>\"0-th projective degree\")",
Inputs => {RationalMap => "Phi", Option => "Strategy"},
Outputs => {
ZZ => {"the degree of ",TT"Phi",". So this value is 1 if and only if (with high probability) the map is birational onto its image."}},
EXAMPLE {
"R = ZZ/33331[x_0..x_4];",
"Phi = (last graph rationalMap legacyRationalMap transpose jacobian(-x_2^3+2*x_1*x_2*x_3-x_0*x_3^2-x_1^2*x_4+x_0*x_2*x_4))||projectiveVariety ideal(random(2,R));",
"? Phi",
"time degree(Phi,Strategy=>\"random point\")",
"time degree(Phi,Strategy=>\"0-th projective degree\")",
"time degree Phi"},
PARA{"Note, as in the example above, that calculation times may vary depending on the strategy used."},
SeeAlso => {(degree,RationalMap),(degreeMap,LegacyRationalMap),(multidegree,ZZ,RationalMap),(point,MultiprojectiveVariety),(symbol ^*,RationalMap)}}

document {
Key => {(degree,RationalMap),(degreeMap,RationalMap)},
Headline => "degree of a multi-rational map",
Usage => "degree Phi",
Inputs => {
RationalMap => "Phi"},
Outputs => {
ZZ => {"the degree of ",TT"Phi",". So this value is 1 if and only if the map is birational onto its image."}},
PARA{"This is just a shortcut for ",TT"(last multidegree Phi)/(degree image Phi)","."},
EXAMPLE {
"ZZ/300007[x_0..x_3], f = legacyRationalMap {x_2^2-x_1*x_3, x_1*x_2-x_0*x_3, x_1^2-x_0*x_2}, g = legacyRationalMap {x_1^2-x_0*x_2, x_0*x_3, x_1*x_3, x_2*x_3, x_3^2};",
"Phi = last graph rationalMap {f,g};",
"degree Phi"},
SeeAlso => {(degree,RationalMap,Option),(degree,LegacyRationalMap),(multidegree,RationalMap),(degreeMap,LegacyRationalMap)}}

document {
Key => {(isMorphism,RationalMap)},
Headline => "whether a multi-rational map is a morphism",
Usage => "isMorphism Phi",
Inputs => {
"Phi" => RationalMap},
Outputs => {
Boolean => {"whether ",TT"Phi"," is a morphism (i.e., everywhere defined)"}},
EXAMPLE {
"ZZ/300007[a..e], f = first graph legacyRationalMap ideal(c^2-b*d,b*c-a*d,b^2-a*c,e), g = legacyRationalMap submatrix(matrix f,{0..2});",
"Phi = rationalMap {f,g};",
"isMorphism Phi",
"Psi = first graph Phi;",
"isMorphism Psi",
"assert((not o3) and o5)"},
SeeAlso => {(isIsomorphism,RationalMap),(isMorphism,LegacyRationalMap)}}

document {
Key => {(symbol _,ZZ,MultiprojectiveVariety)},
Headline => "identity map",
Usage => "1_X",
Inputs => {ZZ => {TT"1"}, MultiprojectiveVariety => "X"},
Outputs => {RationalMap => {"the identity map on ",TT"X"}},
EXAMPLE {"X = PP_QQ^{2,3,1};", "1_X;"},
PARA {"The command ",TT "0_X"," returns instead the empty subscheme of ",TT "X","."},
EXAMPLE {"0_X;"},
SeeAlso => {(rationalMap,MultiprojectiveVariety,MultiprojectiveVariety)}}

document {
Key => {(rationalMap,MultiprojectiveVariety,MultiprojectiveVariety)},
Headline => "get the natural inclusion",
Usage => "rationalMap(X,Y)",
Inputs => {MultiprojectiveVariety => "X",MultiprojectiveVariety => "Y" => {"with ",TEX///$X\subseteq Y$///," (after identifying the ambient spaces)"}},
Outputs => {RationalMap => {"the natural inclusion of ",TEX///$X$///," into ",TEX///$Y$///}},
EXAMPLE {
"R = ZZ/101[a_0,a_1,b_0..b_2,Degrees=>{2:{1,0},3:{0,1}}], S = ZZ/101[c_0,c_1,d_0..d_2,Degrees=>{2:{1,0},3:{0,1}}]",
"I = ideal (random({0,1},R),random({1,1},R)), J = sub(I,vars S)",
"X = projectiveVariety I, Y = projectiveVariety J",
"rationalMap(X,ambient X);",
"rationalMap(X,Y);",
"stopIfError = false;",
"rationalMap(ambient X,X)"},
SeeAlso => {(symbol _,ZZ,MultiprojectiveVariety)}}

document {
Key => {(rationalMap,RationalMap,MultiprojectiveVariety)},
Headline => "change the target of a multi-rational map",
Usage => "rationalMap(Phi,Y)
check rationalMap(Phi,Y)",
Inputs => {RationalMap => "Phi",MultiprojectiveVariety => "Y" => {"which must be compatible with ",TT"Phi"}},
Outputs => {RationalMap => {"defined in the same way as ",TT"Phi"," but with ",TT"Y"," as target"}},
EXAMPLE {
"Phi = rationalMap {super specialQuadraticTransformation 1}",
"Y = image Phi",
"Psi = rationalMap(Phi,Y)"},
SeeAlso => {(check,RationalMap),(symbol <<,RationalMap,MultiprojectiveVariety)}}

document {
Key => {(inverse,RationalMap)},
Headline => "inverse of a birational map",
Usage => "inverse Phi
Phi^-1
inverse(Phi,Verify=>true)
inverse(Phi,Verify=>false)",
Inputs => {RationalMap => "Phi" => {"a birational map"}},
Outputs => {RationalMap => {"the inverse map of ",TT"Phi"}},
PARA{"This function applies a general algorithm to calculate the inverse map passing through the computation of the ",TO2{(graph,RationalMap),"graph"},". Note that by default the option ",TT"Verify"," is set to ",TT"true",", which means that the birationality of the map is verified using ",TO2{(degree,RationalMap),"degree"},TT" Phi == 1"," and ",TO2{(image,RationalMap),"image"},TT" Phi == ",TO2{(target,RationalMap),"target"},TT" Phi","."},
EXAMPLE {
"-- map defined by the quadrics through a rational normal quartic curve
Phi = rationalMap PP_(ZZ/65521)^(1,4);",
"-- we see Phi as a dominant map
Phi = rationalMap(Phi,image Phi);",
"inverse Phi;",
"Psi = last graph Phi;",
"inverse Psi;",
"Eta = first graph Psi;",
"inverse Eta;",
"assert(Phi * Phi^-1 == 1 and Phi^-1 * Phi == 1)",
"assert(Psi * Psi^-1 == 1 and Psi^-1 * Psi == 1)",
"assert(Eta * Eta^-1 == 1 and Eta^-1 * Eta == 1)"},
SeeAlso => {(graph,RationalMap),(symbol *,RationalMap,RationalMap),(symbol ==,RationalMap,RationalMap),(degree,RationalMap),(image,RationalMap),(inverse,LegacyRationalMap),inverse2},
Caveat => {"If the option ",TT"Verify"," is set to ",TT"false"," (which is preferable for efficiency), then no test is done to check that the map is birational, and if not then often the error is not thrown at all and a nonsense answer is returned."},
References => {"ArXiv preprint: ",HREF{"https://arxiv.org/abs/2101.04503","Computations with rational maps between multi-projective varieties"},"."}}

document {
Key => {inverse2,(inverse2,RationalMap)},
Headline => "inverse of a birational map using a faster algorithm for a special class of maps",
Usage => "inverse2 Phi
inverse2(Phi,Verify=>true)
inverse2(Phi,Verify=>false)",
Inputs => {RationalMap => "Phi" => {"a birational map of so-called ",EM"multi-linear type"}},
Outputs => {RationalMap => {"the inverse map of ",TT"Phi"}},
PARA{"This assumes that the ",TO2{(graph,RationalMap),"graph"}," of the input map ",TT"Phi"," is defined by a ",EM "simplified"," system of equations, which may not be true. If the option ",TT"Verify"," is set to ",TT"true",", which is the default choice, then it is verified that the left and right composition of ",TT"Phi"," with the returned map is the identity, throwing an error if this is not the case."},
EXAMPLE {
"K = ZZ/10000019;",
"-- map defined by the cubics through the secant variety to the rational normal curve of degree 6
Phi = rationalMap legacyRationalMap(ring PP_K^6,ring GG_K(2,4),gens ideal PP_K([6],2));",
"Psi = inverse2 Phi;",
"assert(Phi * Psi == 1)",
"Phi' = Phi || Phi;",
"Psi' = inverse2 Phi';",
"assert(Phi' * Psi' == 1)"},
SeeAlso => {(inverse,RationalMap),(symbol <==>,RationalMap,RationalMap)}}

document {
Key => {(isIsomorphism,RationalMap)},
Headline => "whether a birational map is an isomorphism",
Usage => "isIsomorphism Phi",
Inputs => {"Phi" => RationalMap},
Outputs => {Boolean => {"whether ",TT"Phi"," is an isomorphism"}},
EXAMPLE {
"-- map defined by the quadrics through a twisted cubic curve
ZZ/33331[a..d]; f = legacyRationalMap {c^2-b*d,b*c-a*d,b^2-a*c};",
"Phi = rationalMap {f,f};",
"isIsomorphism Phi",
"Psi = first graph Phi;",
"isIsomorphism Psi",
"Eta = first graph Psi;",
"isIsomorphism Eta",
"assert(o8 and (not o6) and (not o4))"},
SeeAlso => {(inverse,RationalMap),(isMorphism,RationalMap)}}

document {
Key => {baseLocus,(baseLocus,RationalMap),(baseLocus,LegacyRationalMap)},
Headline => "the base locus of a multi-rational map",
Usage => "baseLocus Phi",
Inputs => {RationalMap => "Phi"},
Outputs => {MultiprojectiveVariety => {"the base locus of ",TT"Phi",", that is, the locus where it is not defined"}},
EXAMPLE lines ///t = gens ring PP_(ZZ/33331)^5;
Phi = rationalMap {legacyRationalMap {t_0,t_1,t_2},legacyRationalMap {t_3,t_4,t_5}};
X = baseLocus Phi;
describe X
Psi = inverse(Phi|random(3,baseLocus Phi));
Y = baseLocus Psi;
describe Y///,
SeeAlso => {(isMorphism,RationalMap),(ideal,LegacyRationalMap)}}

document {
Key => {(projectiveVariety,MultidimensionalMatrix)},
Headline => "the multi-projective variety defined by a multi-dimensional matrix",
Usage => "projectiveVariety A",
Inputs => {MultidimensionalMatrix => "A" => {"an ",TEX///$n$///,"-dimensional matrix of shape ",TEX///$(k_1+1)\times\cdots\times (k_n+1)$///}},
Outputs => {MultiprojectiveVariety => {"the corresponding hypersurface of multi-degree ",TEX///$(1,\ldots,1)$///," on the product of projective spaces ",TEX///$\mathbb{P}^{k_1}\times\cdots\times\mathbb{P}^{k_n}$///}},
PARA {"In particular, we have ",TO2{(determinant,MultidimensionalMatrix),"det"},TT" A != 0"," if and only if ",TO2{(dim,MultiprojectiveVariety),"dim"}," ",TO2{(singularLocus,MultiprojectiveVariety),"singularLocus"},TT"(projectiveVariety A) == -1","."},
EXAMPLE {
"K = ZZ/33331;",
"A = randomMultidimensionalMatrix({2,2,3},CoefficientRing=>K)",
"det A",
"X = projectiveVariety A;",
"dim singularLocus X",
"B = multidimensionalMatrix {{{9492_K, 13628, -9292}, {9311, -5201, -16439}}, {{11828, -16301, 8162}, {15287, 8345, -2094}}}",
"det B",
"Y = projectiveVariety B;",
"dim singularLocus Y"},
SeeAlso => {(det,MultidimensionalMatrix),(singularLocus,MultiprojectiveVariety)}}

document {
Key => {(symbol |,RationalMap,MultiprojectiveVariety),(symbol |,LegacyRationalMap,MultiprojectiveVariety),(symbol |,RationalMap,List)},
Headline => "restriction of a multi-rational map",
Usage => "Phi | Z",
Inputs => {RationalMap => "Phi" => { TEX///$\Phi:X \dashrightarrow Y$///},
MultiprojectiveVariety => "Z" => {"a subvariety of ",TEX///$X$///}},
Outputs => {RationalMap => {"the restriction of ",TEX///$\Phi$///," to ",TEX///$Z$///,", ",TEX///$\phi|_{Z}: Z \dashrightarrow Y$///}},
EXAMPLE {
"ZZ/33331[x_0..x_3], f = legacyRationalMap {x_2^2-x_1*x_3,x_1*x_2-x_0*x_3,x_1^2-x_0*x_2}, g = legacyRationalMap {x_2^2-x_1*x_3,x_1*x_2-x_0*x_3};",
"Phi = last graph rationalMap {f,g};",
"Z = (source Phi) * projectiveVariety ideal random({1,1,2},ring ambient source Phi);",
"Phi' = Phi|Z;",
"source Phi'",
"assert(image Phi' == Phi Z)"},
PARA{"The following is a shortcut to take restrictions on random hypersurfaces as above."},
EXAMPLE {"Phi|{1,1,2};"},
SeeAlso => {(symbol ||,RationalMap,MultiprojectiveVariety),(symbol |,LegacyRationalMap,Ideal),(symbol *,MultiprojectiveVariety,MultiprojectiveVariety)}}

document {
Key => {(symbol ||,RationalMap,MultiprojectiveVariety),(symbol ||,LegacyRationalMap,MultiprojectiveVariety),(symbol ||,RationalMap,List)},
Headline => "restriction of a multi-rational map",
Usage => "Phi || Z",
Inputs => {RationalMap => "Phi" => { TEX///$\Phi:X \dashrightarrow Y$///},
MultiprojectiveVariety => "Z" => {"a subvariety of ",TEX///$Y$///}},
Outputs => {
RationalMap => {"the restriction of ",TEX///$\Phi$///," to ",TEX///${\Phi}^{(-1)} Z$///,", ",TEX///${{\Phi}|}_{{\Phi}^{(-1)} Z}: {\Phi}^{(-1)} Z \dashrightarrow Z$///}},
EXAMPLE {
"ZZ/33331[x_0..x_3], f = legacyRationalMap {x_2^2-x_1*x_3,x_1*x_2-x_0*x_3,x_1^2-x_0*x_2}, g = legacyRationalMap {x_2^2-x_1*x_3,x_1*x_2-x_0*x_3};",
"Phi = last graph rationalMap {f,g};",
"Z = projectiveVariety ideal random({1,2},ring target Phi);",
"Phi' = Phi||Z;",
"target Phi'",
"assert(source Phi' == Phi^* Z)"},
PARA{"The following is a shortcut to take restrictions on random hypersurfaces as above."},
EXAMPLE {"Phi||{1,2};"},
SeeAlso => {(symbol |,RationalMap,MultiprojectiveVariety),(symbol ||,LegacyRationalMap,Ideal),(symbol ^*,RationalMap)}}

document {
Key => {(symbol |,RationalMap,RationalMap),(symbol |,LegacyRationalMap,RationalMap),(symbol |,RationalMap,LegacyRationalMap),(symbol |,LegacyRationalMap,LegacyRationalMap)},
Headline => "product of multi-rational maps",
Usage => "Phi | Psi",
Inputs => {RationalMap => "Phi" => { TEX///$\Phi:X \dashrightarrow Y$///},
RationalMap => "Psi" => { TEX///$\Psi:X \dashrightarrow Z$///}},
Outputs => {RationalMap => {"the rational map ",TEX///$X \dashrightarrow Y\times Z$///," defined by ",TEX///$p\mapsto (\Phi(p),\Psi(p))$///,"; in other words, it is the map defined by the ",TO2{(symbol |,List,List),"join"}," of ",TO2{(factor,RationalMap),"factor"},TT" Phi"," with ",TO2{(factor,RationalMap),"factor"},TT" Psi"}},
EXAMPLE {
"Phi = rationalMap({veronese(1,2,ZZ/33331)},Dominant=>true);",
"Psi = rationalMap {veronese(1,3,ZZ/33331)};",
"(X,Y,Z) = (source Phi,target Phi,target Psi);",
"Eta = Phi | Psi;",
"Eta | Phi;",
"Phi | Psi | Eta;",
"super oo;",
"rationalMap(oo,image oo);"},
SeeAlso => {(symbol ||,RationalMap,RationalMap),(symbol |,List,List),(factor,RationalMap),(symbol *,MultiprojectiveVariety,MultiprojectiveVariety),(super,RationalMap)}}

document {
Key => {(symbol ||,RationalMap,RationalMap),(symbol ||,RationalMap,LegacyRationalMap),(symbol ||,LegacyRationalMap,RationalMap),(symbol ||,LegacyRationalMap,LegacyRationalMap)},
Headline => "product of multi-rational maps",
Usage => "Phi || Psi",
Inputs => {RationalMap => "Phi" => { TEX///$\Phi:X \dashrightarrow Y$///},
RationalMap => "Psi" => { TEX///$\Psi:Z \dashrightarrow W$///}},
Outputs => {RationalMap => {"the rational map ",TEX///$\Phi\times\Psi:X\times Z \dashrightarrow Y\times W$///," defined by ",TEX///$\Phi\times\Psi(p,q) = (\Phi(p),\Psi(q))$///}},
EXAMPLE {
"Phi = rationalMap({veronese(1,4,ZZ/33331)},Dominant=>true);",
"Psi = last graph rationalMap PP_(ZZ/33331)^(1,3);",
"(X,Y,Z,W) = (source Phi,target Phi,source Psi,target Psi);",
"Eta = Phi || Psi;",
"Psi || Eta;",
"Psi || Eta || Phi;",
"assert(oo == (Psi || Eta) || Phi and (Psi || Eta) || Phi == Psi || (Eta || Phi))"},
SeeAlso => {(symbol |,RationalMap,RationalMap)}}

document {
Key => {(super,RationalMap)},
Headline => "get the multi-rational map whose target is a product of projective spaces",
Usage => "super Phi",
Inputs => {RationalMap => "Phi" => {"whose target is a subvariety ",TEX///$Y\subseteq\mathbb{P}^{k_1}\times\cdots\times\mathbb{P}^{k_n}$///}},
Outputs => {RationalMap => {"the composition of ",TT"Phi"," with the inclusion of ",TEX///$Y$///," into ",TEX///$\mathbb{P}^{k_1}\times\cdots\times\mathbb{P}^{k_n}$///}},
EXAMPLE {
"Phi = rationalMap{legacyRationalMap(veronese(1,2,ZZ/33331),Dominant=>true),legacyRationalMap(veronese(1,3,ZZ/33331),Dominant=>true)};",
"super Phi;",
"Psi = rationalMap(Phi,image Phi);",
"super Psi == super Phi"},
SeeAlso => {(target,RationalMap),(ambient,MultiprojectiveVariety),(super,LegacyRationalMap)}}

document {
Key => {(trim,RationalMap),(trim,LegacyRationalMap)},
Headline => "trim the target of a multi-rational map",
Usage => "trim Phi",
Inputs => {RationalMap => "Phi" => {"from ",ofClass MultiprojectiveVariety," ",TEX///$X$///," to ",TEX///$\mathbb{P}^{k_1}\times\cdots\times\mathbb{P}^{k_n}$///}},
Outputs => {RationalMap => {"from ",TEX///$X$///," to ",TEX///$\mathbb{P}^{s_1}\times\cdots\times\mathbb{P}^{s_n}$///,", with ",TEX///$s_i\leq k_i$///,", which is isomorphic to the original map, but whose image is not contained in any hypersurface of multidegree ",TEX///$(d_1,\ldots,d_n)$///," with ",TEX///$\sum_{i=1}^n d_i = 1$///}},
EXAMPLE {
"K = ZZ/33331; C = PP_K^(1,4); -- rational normal quartic curve",
"Phi = rationalMap C; -- map defined by the quadrics through C",
"Q = random(2,C); -- random quadric hypersurface through C",
"Phi = Phi|Q;",
"image Phi",
"Psi = trim Phi;",
"image Psi",
"Phi || Phi || Psi;",
"image oo",
"trim (Phi || Phi || Psi);",
"image oo"}}

document {
Key => {(random,List,MultiprojectiveVariety),(random,ZZ,MultiprojectiveVariety)},
Headline => "get a random hypersurface of given multi-degree containing a multi-projective variety",
Usage => "random(d,X)",
Inputs => {List => "d" => {"a list of ",TEX///$n$///," nonnegative integers"},
MultiprojectiveVariety => "X" => {"a subvariety of ",TEX///$\mathbb{P}^{k_1}\times\cdots\times\mathbb{P}^{k_n}$///}},
Outputs => {MultiprojectiveVariety => {"a random hypersurface in ",TEX///$\mathbb{P}^{k_1}\times\cdots\times\mathbb{P}^{k_n}$///," of multi-degree ",TEX///$d$///," containing ",TEX///$X$///}},
PARA{"More generally, if ",TT"d"," is a list of multi-degrees, then the output is the intersection of the hypersurfaces ",TT "random(d_i,X)","."},
EXAMPLE {
"X = PP_(ZZ/65521)^(1,3); -- twisted cubic curve",
"random({2},X);",
"ideal oo",
"random({{2},{2}},X);",
"ideal oo",
"X = X^2;",
"random({1,2},X);",
"ideal oo",
"random({{1,2},{1,2},{2,0}},X);",
"degrees oo"},
SeeAlso => {(random,MultiprojectiveVariety)}}

document {
Key => {(random,MultiprojectiveVariety)},
Headline => "apply a random automorphism of the ambient multi-projective space",
Usage => "random X",
Inputs => {MultiprojectiveVariety => "X" => {"a subvariety of ",TEX///$\mathbb{P}^{k_1}\times\cdots\times\mathbb{P}^{k_n}$///}},
Outputs => {MultiprojectiveVariety => {"the image of ",TEX///$X$///," under the action of a random element of ",TEX///$\mathrm{Aut}(\mathbb{P}^{k_1})\times\cdots\times\mathrm{Aut}(\mathbb{P}^{k_n})$///}},
EXAMPLE {
"K = ZZ/65521;",
"X = PP_K^({1,1},{2,3});",
"ideal X",
"Y = random X;",
"ideal Y"},
SeeAlso => {(random,List,MultiprojectiveVariety),(permute,MultiprojectiveVariety,List),(symbol ===>,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety)}}

document {
Key => {(permute,MultiprojectiveVariety,List)},
Headline => "permute the factors of the ambient multi-projective space",
Usage => "permute(X,s)",
Inputs => {"X" => MultiprojectiveVariety => {"a subvariety of ",TEX///$\mathbb{P}^{k_0}\times\mathbb{P}^{k_1}\times\cdots\times\mathbb{P}^{k_{n}}$///},
"s" => List => {"a permutation of the set ",TEX///$\{0,1,\ldots,n\}$///}},
Outputs => {RationalMap => {"an isomorphism from ",TEX///$X$///," to a subvariety of ",TEX///$\mathbb{P}^{k_{s(0)}}\times\mathbb{P}^{k_{s(1)}}\times\cdots\times\mathbb{P}^{k_{s(n)}}$///}},
EXAMPLE {
"X = PP_(ZZ/33331)^{2,3,1};",
"f = permute(X,{1,0,2});",
"assert isIsomorphism f",
"Y = random({0,1,1},0_X);",
"g = permute(Y,{2,0,1});",
"assert isIsomorphism g"},
SeeAlso => {(permute,MultidimensionalMatrix,List)}}

document {
Key => {(shape,MultiprojectiveVariety)},
Headline => "shape of the ambient multi-projective space of a multi-projective variety",
Usage => "shape X",
Inputs => {"X" => MultiprojectiveVariety => {"a subvariety of ",TEX///$\mathbb{P}^{k_1}\times\cdots\times\mathbb{P}^{k_{n}}$///}},
Outputs => {List => {"the list of integers ",TEX///$\{k_1, \ldots, k_n\}$///}},
EXAMPLE {
"X = PP_(ZZ/65521)^{2,3,1};",
"shape X",
"p = point X;",
"shape p"},
SeeAlso => {(shape,MultidimensionalMatrix)}}

document {
Key => {(show,RationalMap),(show,LegacyRationalMap)},
Headline => "display a multi-rational map",
Usage => "show Phi",
Inputs => {"Phi" => RationalMap},
Outputs => {{"a formatted description of ",TT"Phi",", displayed as a net or as TeX depending on the interface"}},
EXAMPLE {
"Phi = inverse first graph last graph rationalMap PP_(ZZ/33331)^(1,3)",
"describe Phi",
"show Phi"},
SeeAlso => {(describe,RationalMap)}}

document {
Key => {degreeSequence,(degreeSequence,RationalMap),(degreeSequence,LegacyRationalMap)},
Headline => "the (multi)-degree sequence of a (multi)-rational map",
Usage => "degreeSequence Phi",
Inputs => {"Phi" => RationalMap},
Outputs => {List => {"the list of the degree sequences for the rational maps returned by ",TO2{(factor,RationalMap),"factor"},TT" Phi","."}},
EXAMPLE {
"Phi = inverse first graph last graph rationalMap PP_(ZZ/33331)^(1,3);",
"degreeSequence Phi"},
SeeAlso => {(factor,RationalMap)},
References => {HREF{"https://www.sciencedirect.com/science/article/pii/S0021869304001930","Cremona transformations and some related algebras"},", by A. Simis."}}

document {
Key => {(describe,RationalMap),(symbol ?,RationalMap)},
Headline => "describe a multi-rational map",
Usage => "describe Phi
? Phi",
Inputs => {"Phi" => RationalMap},
Outputs => {{"a description of ",TT"Phi"}},
PARA{TT"? Phi"," is a lite version of ",TT"describe Phi",". The latter has a different behavior than ",TO (describe,LegacyRationalMap),", since it performs computations."},
EXAMPLE {
"g = graph rationalMap PP_(ZZ/65521)^(1,4);",
"Phi = rationalMap((factor first g)|(factor last g));",
"? Phi",
"image Phi;",
"? Phi",
"describe Phi",
"? Phi"},
SeeAlso => {(describe,MultiprojectiveVariety),(show,RationalMap)}}

document {
Key => {(describe,MultiprojectiveVariety),(symbol ?,MultiprojectiveVariety)},
Headline => "describe a multi-projective variety",
Usage => "describe X
? X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => {{"a description of ",TT"X"}},
PARA{TT"? X"," is a lite version of ",TT"describe X","."},
EXAMPLE {
"X = source graph rationalMap PP_(ZZ/65521)^(1,3);",
"? X",
"describe X",
"? image segre X"},
SeeAlso => {(describe,RationalMap)}}

document {
Key => {(symbol !,EmbeddedProjectiveVariety),sumUp,(sumUp,EmbeddedProjectiveVariety)},
Headline => "print a more detailed description of an embedded projective variety",
Usage => "X!
sumUp X",
Inputs => {"X" => EmbeddedProjectiveVariety},
EXAMPLE lines ///
K = ZZ/333331; K[t_0..t_5];
X = projectiveVariety ideal(t_4^2-t_3*t_5,t_2*t_4-t_1*t_5,t_2*t_3-t_1*t_4,t_2^2-t_0*t_5,t_1*t_2-t_0*t_4,t_1^2-t_0*t_3);
X!
K[x_0..x_7];
X = projectiveVariety ideal(x_5*x_6-x_4*x_7,x_4*x_6-x_3*x_7,x_2*x_6-x_1*x_7,x_1*x_6-x_0*x_7,x_4^2-x_3*x_5,x_2*x_4-x_1*x_5,x_1*x_4-x_0*x_5,x_2*x_3-x_0*x_5,x_1*x_3-x_0*x_4,x_1^2-x_0*x_2);
X!
(random({2},X))!
(random({{2},{2}},X))!///,
SeeAlso => {(describe,MultiprojectiveVariety),(symbol ?,MultiprojectiveVariety)}}

document {
Key => {(clean,RationalMap),(clean,LegacyRationalMap)},
Headline => "clean the internal information of a multi-rational map",
Usage => "clean Phi",
Inputs => {"Phi" => RationalMap},
Outputs => {RationalMap => {"which is identical to ",TT"Phi",", but new to the system"}},
PARA{"This is only useful for comparing computation times for various algorithms."},
EXAMPLE {"Phi = 1_(PP_QQ^2);", "Psi = clean Phi;", "Phi == Psi", "Phi === Psi"}}

document {
Key => {(symbol **,RationalMap,Ring)},
Headline => "change the coefficient ring of a multi-rational map",
Usage => "Phi ** K",
Inputs => {RationalMap => "Phi" => {"defined over a coefficient ring ",TT"F"},
Ring => "K" => {"the new coefficient ring (which must be a field)"}},
Outputs => {RationalMap => {"a multi-rational map defined over ",TT"K",", obtained by coercing the coefficients of the multi-forms defining ",TT"Phi", " into ",TT"K"}},
PARA {"It is necessary that all multi-forms in the old coefficient ring ",TT"F"," can be automatically coerced into the new coefficient ring ",TT"K","."},
EXAMPLE {
"Phi = inverse first graph rationalMap PP_QQ^(2,2);",
"describe Phi",
"K = ZZ/65521;",
"Phi' = Phi ** K;",
"describe Phi'",
"Phi'' = Phi ** frac(K[t]);",
"describe Phi''"},
SeeAlso => {(coefficientRing,RationalMap),(symbol **,LegacyRationalMap,Ring),(symbol **,MultiprojectiveVariety,Ring)}}

document {
Key => {(symbol **,MultiprojectiveVariety,Ring)},
Headline => "change the coefficient ring of a multi-projective variety",
Usage => "X ** K",
Inputs => {MultiprojectiveVariety => "X" => {"defined over a coefficient ring ",TT"F"},
Ring => "K" => {"the new coefficient ring (which must be a field)"}},
Outputs => {MultiprojectiveVariety => {"a multi-projective variety defined over ",TT"K",", obtained by coercing the coefficients of the multi-forms defining ",TT"X", " into ",TT"K"}},
PARA {"It is necessary that all multi-forms in the old coefficient ring ",TT"F"," can be automatically coerced into the new coefficient ring ",TT"K","."},
EXAMPLE {
"use ring PP_QQ^{2,3};",
"X = projectiveVariety ideal(x1_2^2-x1_1*x1_3,x1_1*x1_2-x1_0*x1_3,x1_1^2-x1_0*x1_2,x0_1^2-x0_0*x0_2);",
"ideal X",
"K = ZZ/65521;",
"X' = X ** K;",
"ideal X'"},
SeeAlso => {(coefficientRing,MultiprojectiveVariety),(symbol **,RationalMap,Ring)}}

document {
Key => {"shortcuts",(rationalMap,MultiprojectiveVariety),(rationalMap,MultiprojectiveVariety,List),(rationalMap,MultiprojectiveVariety,ZZ),(rationalMap,MultiprojectiveVariety,ZZ,ZZ),(rationalMap,LegacyRationalMap)},
Headline => "Some convenient shortcuts for multi-rational maps whose target is an embedded projective variety",
Usage => "rationalMap X <==> rationalMap {legacyRationalMap ideal X}
rationalMap(X,a) <==> rationalMap {legacyRationalMap(ideal X,a)}
rationalMap(X,a,b) <==> rationalMap {legacyRationalMap(ideal X,a,b)}
rationalMap f <==> rationalMap {f}",
Inputs => {
"X" => MultiprojectiveVariety,
"a" => ZZ => {"or ",ofClass List," of integers"},
"b" => ZZ,
"f" => LegacyRationalMap},
EXAMPLE {
"X = PP_QQ^(1,3);",
"a = 4, b = 2;",
"phi = rationalMap X;",
"assert(phi <==> rationalMap {legacyRationalMap ideal X})",
"phi = rationalMap(X,a);",
"assert(phi <==> rationalMap {legacyRationalMap(ideal X,a)})",
"phi = rationalMap(X,a,b);",
"assert(phi <==> rationalMap {legacyRationalMap(ideal X,a,b)})"},
PARA{"If you want to consider ",TEX///$X$///," as a subvariety of another multi-projective variety ",TEX///$Y$///,", you may use the command ",TT///X_Y///,". For instance, ",TT///rationalMap(X_Y,a)///," returns the rational map from ",TEX///$Y$///," defined by a basis of the linear system ",TEX///$|H^0(Y,\mathcal{I}_{X\subseteq Y}(a))|$///," (basically, this is equivalent to ",TT"trim((rationalMap(X,a))|Y)",")."},
EXAMPLE {
"Y = random(3,X);",
"rationalMap(X_Y,a);",
"rationalMap X_Y;"},
SeeAlso => {(legacyRationalMap,Ideal),(legacyRationalMap,Ideal,ZZ),(legacyRationalMap,Ideal,ZZ,ZZ),(symbol <==>,RationalMap,RationalMap),toLegacyRationalMap}}

document {
Key => {toLegacyRationalMap,(toLegacyRationalMap,RationalMap)},
Headline => "convert a multi-rational map with embedded projective target to a legacy rational map",
Usage => "toLegacyRationalMap Phi",
Inputs => {"Phi" => RationalMap => {"whose target is ",ofClass EmbeddedProjectiveVariety}},
Outputs => {LegacyRationalMap => {"which is mathematically equal to ",TT"Phi"," but represented as an object of the class ",TO LegacyRationalMap," of the package ",TO Cremona}},
PARA{"This is useful when you need to use tools from the package ",TO Cremona,"."},
EXAMPLE {
"Phi = rationalMap(PP_QQ^(1,4),Dominant=>true);",
"class Phi",
"f = toLegacyRationalMap Phi;",
"class f",
"assert(Phi == f and Phi =!= f)"},
SeeAlso => {(rationalMap,LegacyRationalMap)}}

document {
Key => {(variety,EmbeddedProjectiveVariety)},
Headline => "convert an embedded projective variety into a built-in projective variety",
Usage => "variety X",
Inputs => {"X" => EmbeddedProjectiveVariety},
Outputs => {ProjectiveVariety => {"which is mathematically equal to ",TT"X"}},
EXAMPLE {
"X = PP_QQ^(2,2);",
"class X",
"X' = variety X;",
"class X'",
"assert(ring X === ring X')"}}

document {
Key => {(dual,EmbeddedProjectiveVariety)},
Headline => "the variety projectively dual to an embedded projective variety",
Usage => "dual X",
Inputs => {"X" => EmbeddedProjectiveVariety},
Outputs => {EmbeddedProjectiveVariety => {"which is projectively dual to ",TEX///$X$///}},
EXAMPLE {"X = PP_QQ^(2,2);","X' = dual X;", "describe X'","assert(dual X' == X)"},
SeeAlso => {(conormalVariety,EmbeddedProjectiveVariety),dualVariety,tangentSpace}}

document {
Key => {linearlyNormalEmbedding,(linearlyNormalEmbedding,EmbeddedProjectiveVariety)},
Headline => "get the linearly normal embedding",
Usage => "linearlyNormalEmbedding X",
Inputs => {"X" => EmbeddedProjectiveVariety},
Outputs => {{"an ",TO2{RationalMap,"isomorphism"}," from ",TT"X"," to a linearly normal variety, whose inverse is a linear projection"}},
EXAMPLE {"K = ZZ/333331;",
"X = PP_K^(1,7); -- rational normal curve of degree 7",
"f = linearlyNormalEmbedding X;",
"Y = (rationalMap {for i to 3 list random(1,ring ambient X)}) X; -- an isomorphic projection of X in PP^3",
"g = linearlyNormalEmbedding Y;",
"assert(isIsomorphism g)",
"describe g"},
Caveat => {"This is an experimental function."}}

document {
Key => {linearSpan,(linearSpan,EmbeddedProjectiveVariety),(linearSpan,List)},
Headline => "the linear span of an embedded projective variety",
Usage => "linearSpan X",
Inputs => {"X" => EmbeddedProjectiveVariety => {" (resp., a list of ",TO2{EmbeddedProjectiveVariety,"embedded projective varieties"},")"}},
Outputs => {EmbeddedProjectiveVariety => {"the linear span of ",TT"X"," (resp., of the ",TO2{(⋃,List),"union"}," of the members of ",TT"X",")"}},
EXAMPLE {"P = PP_(ZZ/333331)^7;",
"S = apply(3,i -> point P)",
"L = linearSpan ⋃ S;",
"assert(L == linearSpan S)",
"assert(dim L == 2 and degree L == 1)"}}

document {
Key => {tangentSpace,(tangentSpace,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety)},
Headline => "tangent space to a projective variety at a point",
Usage => "tangentSpace(X,p)
tangentSpace(p,X)",
Inputs => {"X" => EmbeddedProjectiveVariety,"p" => EmbeddedProjectiveVariety => {"a point on ",TEX///$X$///}},
Outputs => {EmbeddedProjectiveVariety => {"the embedded tangent space ",TEX///$T_p(X)$///," to ",TEX///$X$///," at the point ",TEX///$p$///}},
EXAMPLE {"X = PP_(ZZ/333331)^(3,2);",
"p := point X",
"tangentSpace(X,p)"},
SeeAlso => {(tangentCone,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety),(singularLocus,MultiprojectiveVariety),(dual,EmbeddedProjectiveVariety),(point,MultiprojectiveVariety)}}

typValTanCone := typicalValues#tangentCone;
typicalValues#tangentCone = EmbeddedProjectiveVariety;
document {
Key => {(tangentCone,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety)},
Headline => "tangent cone to a projective variety at a point",
Usage => "tangentCone(X,p)
tangentCone(p,X)",
Inputs => {"X" => EmbeddedProjectiveVariety,"p" => EmbeddedProjectiveVariety => {"a point on ",TEX///$X$///}},
Outputs => {EmbeddedProjectiveVariety => {"the embedded tangent cone ",TEX///$C_p(X)$///," to ",TEX///$X$///," at the point ",TEX///$p$///}},
EXAMPLE {"Y = random(3,0_(PP_(ZZ/333331)^6)), q = point Y, j = parametrize tangentSpace(Y,q);",
"(X, p) = (j^* Y, j^* q);",
"C = tangentCone(X,p);",
"describe C",
"assert(isSubset(C,tangentSpace(X,p)) and coneOfLines(C,p) == C)"},
SeeAlso => {(tangentSpace,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety),(tangentCone,Ideal),coneOfLines}}
typicalValues#tangentCone = typValTanCone;

document {Key => {coneOfLines,(coneOfLines,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety)},
Headline => "cone of lines on a subvariety passing through a point",
Usage => "coneOfLines(X,p)
coneOfLines(p,X)",
Inputs => {"X" => EmbeddedProjectiveVariety => {"a subvariety of ", TEX///$\mathbb{P}^n$///}, "p" => EmbeddedProjectiveVariety => {"a point on ", TEX///$X$///}},
Outputs => {EmbeddedProjectiveVariety => {"the subscheme of ",TEX///$\mathbb{P}^n$///, " consisting of the union of all lines contained in ",TEX///$X$///, " and passing through ",TEX///$p$///}},
PARA{"In the example below we compute the cone of lines passing through the generic point of a smooth del Pezzo fourfold in ",TEX///$\mathbb{P}^7$///, "."},
EXAMPLE {"K := frac(QQ[a,b,c,d,e]); t = gens ring PP_K^4; phi = rationalMap {minors(2,matrix{{t_0,t_1,t_2},{t_1,t_2,t_3}}) + t_4};", "X = image phi;", "ideal X", "p := projectiveVariety minors(2,(vars K)||(vars ring PP_K^4))", "coneOfLines(X,phi p)", "ideal oo"},
SeeAlso => (tangentCone,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety)}

document {Key => {(cone,EmbeddedProjectiveVariety)},
Headline => "cone over an embedded projective variety",
Usage => "cone X",
Inputs => {"X" => EmbeddedProjectiveVariety => {"a subvariety of ",TEX///$\mathbb{P}^n$///}},
Outputs => {RationalMap => {"the projection ",TEX///$C(X)\dashrightarrow X$///," from the vertex of the cone ",TEX///$C(X)\subset\mathbb{P}^{n+1}$///," over ",TEX///$X$///}},
PARA{"The cone is the source of the returned map and its vertex is the base locus of the map."},
PARA{"In the example below, we take the cone over the Veronese surface in ",TEX///$\mathbb{P}^5$///,"."},
EXAMPLE {"X = PP_(ZZ/1009)^(2,2);",
"f = cone X;",
"? f",
"C = source f;",
"describe C",
"p = baseLocus f",
"assert(dim C == dim X + 1 and dim tangentSpace(C,p) == 6)"},
SeeAlso => {(baseLocus,RationalMap),(tangentCone,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety)}}

document {Key => {sectionalGenus,(sectionalGenus,EmbeddedProjectiveVariety)},
Headline => "the sectional genus of an embedded projective variety",
Usage => "sectionalGenus X",
Inputs => {"X" => EmbeddedProjectiveVariety => {"a positive dimensional variety"}},
Outputs => {ZZ => {"the sectional arithmetic genus of ",TT"X"}},
EXAMPLE {"X = PP_QQ^(3,2);",
"sectionalGenus X"},
SeeAlso => (genera,ProjectiveVariety)}

document {Key => {(decompose,MultiprojectiveVariety)},
Headline => "irreducible components of a variety",
Usage => "decompose X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => {List => {"the list of ",TO2{MultiprojectiveVariety,"multi-projective varieties"}," defined by the minimal associated primes of the ",TO2{(ideal,MultiprojectiveVariety),"ideal"}," of ",TT"X"}},
PARA {"This calculation is performed using the function ",TO (decompose,Ideal),"."},
EXAMPLE {"C = PP_(ZZ/100003)^(1,4);",
"L = linearSpan sum{point C,point C}, L' = linearSpan sum{point C,point ambient C};",
"X = ⋃ {C,L,L'};",
"D = decompose X",
"assert(X == ⋃ D)"},
SeeAlso => {(support,MultiprojectiveVariety),(top,MultiprojectiveVariety),(decompose,Ideal)}}

document {Key => {(degrees,MultiprojectiveVariety)},
Headline => "degrees for the minimal generators",
Usage => "degrees X",
Inputs => {"X" => MultiprojectiveVariety},
Outputs => {{"the list of multi-degrees for the minimal generators of the ",TO2{(ideal,MultiprojectiveVariety),"ideal"}," of ",TT"X"}},
EXAMPLE {"X = ⋃ for i to 10 list point PP_(ZZ/33331)^{2,3};", "? X", "degrees X"}}

document {
Key => {(symbol ===>,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety), (symbol <===,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety)},
Headline => "try to find an isomorphism between two projective varieties",
Usage => "X ===> Y
Y <=== X",
Inputs => {"X" => EmbeddedProjectiveVariety,"Y" => EmbeddedProjectiveVariety => {"projectively equivalent to ",TT "X"}},
Outputs => {RationalMap => {"an isomorphism of the ambient spaces that sends ",TT"X"," to ",TT"Y"," (or an error if it fails)"}},
PARA{"This recursively tries to find an isomorphism between the base loci of the ",TO2{(parametrize,MultiprojectiveVariety),"parametrizations"},". For varieties projectively equivalent to Segre products ",TEX///$\mathbb{P}^a\times\mathbb{P}^b$///," or to cones over them, the isomorphism is instead obtained from their determinantal representations."},
PARA{"In the following example, ",TEX///$X$///," and ",TEX///$Y$///," are two random rational normal curves of degree 6 in ",TEX///$\mathbb{P}^6\subset\mathbb{P}^8$///,", and ",TEX///$V$///," (resp., ",TEX///$W$///,") is a random complete intersection of type (2,1) containing ",TEX///$X$///," (resp., ",TEX///$Y$///,")."},
EXAMPLE lines ///K = ZZ/10000019;
(M,N) = (apply(9,i -> random(1,ring PP_K^8)), apply(9,i -> random(1,ring PP_K^8)));
X = projectiveVariety(minors(2,matrix{take(M,6),take(M,{1,6})}) + ideal take(M,-2));
Y = projectiveVariety(minors(2,matrix{take(N,6),take(N,{1,6})}) + ideal take(N,-2));
? X
f = X ===> Y;
f X
f^* Y
V = random({{2},{1}},X);
W = random({{2},{1}},Y);
g = V ===> W;
g||W///,
PARA{"In the next example, ",TEX///$Z\subset\mathbb{P}^9$///," is a random (smooth) del Pezzo sixfold, hence projectively equivalent to ",TEX///$\mathbb{G}(1,4)$///,"."},
EXAMPLE lines ///A = matrix pack(5,for i to 24 list random(1,ring PP_K^9)); A = A - transpose A
Z = projectiveVariety pfaffians(4,A);
? Z
h = Z ===> GG_K(1,4)
h || GG_K(1,4)
show oo///,
SeeAlso => {(parametrize,MultiprojectiveVariety)}}

document {
Key => {(symbol <<,RationalMap,MultiprojectiveVariety),(symbol <<,MultiprojectiveVariety,MultiprojectiveVariety)},
Headline => "force the change of the target in a multi-rational map",
Usage => "Phi << Y",
Inputs => {RationalMap => "Phi" => {"whose image is a subvariety ",TEX///$X\subseteq\mathbb{P}^{k_1}\times\cdots\times\mathbb{P}^{k_n}$///},MultiprojectiveVariety => "Y" => {"a subvariety of ",TEX///$\mathbb{P}^{l_1}\times\cdots\times\mathbb{P}^{l_n}$///," with ",TEX///$k_i\leq l_i$///," for ",TEX///$i=1,\ldots,n$///}},
Outputs => {RationalMap => {"the composition of ",TT"Phi"," with an inclusion of ",TEX///$X$///," into ",TEX///$Y$///," (if this is possible and easy, otherwise an error is generated)"}},
EXAMPLE {
"Phi = parametrize PP_(ZZ/65521)^({1,3},{2,1});",
"X = image Phi;",
"describe X",
"Y = PP^{3,5};",
"Psi = Phi << Y;",
"describe image Psi"},
PARA{"The inclusion ",TEX///$j:X\to Y$///," such that ",TT"Phi * j == Psi"," can be obtained as follows:"},
EXAMPLE {
"j = X << Y;",
"assert(Phi * j == Psi and j == (1_X << Y))"},
SeeAlso => {(rationalMap,RationalMap,MultiprojectiveVariety)}}

document {
Key => {(symbol ++,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety)},
Headline => "join of projective varieties",
Usage => "X ++ Y",
Inputs => {"X" => EmbeddedProjectiveVariety,"Y" => EmbeddedProjectiveVariety => {"in the same ambient projective space of ",TEX///$X$///}},
Outputs => {EmbeddedProjectiveVariety => {"the join of ",TEX///$X$///," and ",TEX///$Y$///,", that is, the closure of the union of lines of the form ",TEX///$\langle p,q\rangle$///,", with ",TEX///$p\in X$///,", ",TEX///$q\in Y$///,", and ",TEX///$p\neq q$///}},
EXAMPLE {"K = ZZ/333331;",
"C = PP_K^(1,5); -- rational normal quintic curve",
"L = linearSpan {point ambient C,point ambient C}; -- random line",
"C ++ L","C ++ C","(point C) ++ (point C) ++ (point C)"}}

typValTanForm := typicalValues#tangentialChowForm;
typicalValues#tangentialChowForm = EmbeddedProjectiveVariety;
document {
Key => {(tangentialChowForm,EmbeddedProjectiveVariety,ZZ)},
Headline => "higher Chow forms of a projective variety",
Usage => "tangentialChowForm(X,s)",
Inputs => {"X" => EmbeddedProjectiveVariety, "s" => ZZ},
Outputs => {EmbeddedProjectiveVariety => {"the subvariety of the appropriate ",TO2{GrassmannianVariety,"Grassmannian"}," defined by ",TO tangentialChowForm,TT"(",TO2{(ideal,MultiprojectiveVariety),"ideal"}," ",TT"X,s)"}},
EXAMPLE {"X = PP_(ZZ/65521)[2,1];", "tangentialChowForm(X,1)", "ambientVariety oo"},
SeeAlso => {(chowForm,EmbeddedProjectiveVariety)}}
typicalValues#tangentialChowForm = typValTanForm;

typValChowForm := typicalValues#chowForm;
typicalValues#chowForm = EmbeddedProjectiveVariety;
document {
Key => {(chowForm,EmbeddedProjectiveVariety)},
Headline => "chow forms of a projective variety",
Usage => "chowForm X",
Inputs => {"X" => EmbeddedProjectiveVariety},
Outputs => {EmbeddedProjectiveVariety => {"the subvariety of the appropriate ",TO2{GrassmannianVariety,"Grassmannian"}," defined by ",TO chowForm,TT" ",TO2{(ideal,MultiprojectiveVariety),"ideal"}," ",TT"X"}},
EXAMPLE {"X = PP_(ZZ/65521)[2,1];", "chowForm X", "ambientVariety oo"},
SeeAlso => {(tangentialChowForm,EmbeddedProjectiveVariety,ZZ)}}
typicalValues#chowForm = typValChowForm;

typValConVar := typicalValues#conormalVariety;
typicalValues#conormalVariety = MultiprojectiveVariety;
document {
Key => {(conormalVariety,EmbeddedProjectiveVariety)},
Headline => "the conormal variety of a projective variety",
Usage => "conormalVariety X",
Inputs => {"X" => EmbeddedProjectiveVariety},
Outputs => {MultiprojectiveVariety => {"the conormal variety of ",TEX///$X$///}},
EXAMPLE {"X = PP_QQ^(2,2);", "C = conormalVariety X;", "p2 = rationalMap last projections C;", "image p2 == dual X"},
SeeAlso => {(dual,EmbeddedProjectiveVariety)}}
typicalValues#conormalVariety = typValConVar;

document {
Key => {(symbol %,MultiprojectiveVariety,MultiprojectiveVariety)},
Headline => "subvariety of a projective variety",
Usage => "X % Y",
Inputs => {"X" => MultiprojectiveVariety,"Y" => MultiprojectiveVariety => {"which contains ",TEX///$X$///}},
Outputs => {MultiprojectiveVariety => {"the same variety ",TEX///$X$///," thought of as a subvariety of ",TEX///$Y$///}},
EXAMPLE {"Y = GG(ZZ/33331,1,4);","p = point Y","p % Y", "Fano p"},
SeeAlso => {ambientVariety,(Fano,EmbeddedProjectiveVariety)}}

document {
Key => {(Fano,ZZ,EmbeddedProjectiveVariety),(Fano,EmbeddedProjectiveVariety)},
Headline => "Fano scheme of a projective variety",
Usage => "Fano(k,X)
Fano(k,X,AffineChartGrass=>...)
Fano X
Fano(X,AffineChartGrass=>...)",
Inputs => {"k" => ZZ => {"optional with default value equal to ",TEX///$\mathrm{dim}(X)$///}, "X" => EmbeddedProjectiveVariety},
Outputs => {EmbeddedProjectiveVariety => {"the subvariety of the ",TO2{GrassmannianVariety,"Grassmannian"}," ",TEX///$\mathbb{G}(k,\mathrm{ambient}(X))$///," that parametrizes the ",TEX///$k$///,"-planes lying on ",TEX///$X$///}},
PARA{"This function is based internally on the function ",TO plucker,", provided by the package ",TO Resultants,". In particular, note that by default the computation is done on a randomly chosen affine chart on the Grassmannian. To change this behavior, you can use the ",TO AffineChartGrass," option."},
EXAMPLE {"K = ZZ/33331;","L = linearSpan {point PP_K^4,point PP_K^4}; -- a line in P^4","p := Fano L","Fano p","assert(Fano p == L)"},
PARA{"If the input is a ",TO2{(symbol %,MultiprojectiveVariety,MultiprojectiveVariety),"subvariety"}," ",TEX///$Y\subset\mathbb{G}(k,\mathbb{P}^n)$///,", then the output is the variety ",TEX///$W\subset\mathbb{P}^n$///," swept out by the linear spaces corresponding to points of ",TEX///$Y$///,". As an example, we now compute a surface scroll ",TEX///$W\subset\mathbb{P}^4$///," over an elliptic curve ",TEX///$Y\subset\mathbb{G}(1,\mathbb{P}^4)$///,"."},
EXAMPLE {"G = GG_K(1,4);","Y := (G * random({{1},{1},{1},{1},{1}},0_G)) % G -- an elliptic curve","W = Fano Y; -- surface swept out by the lines of Y"},
PARA{"We can recover the subvariety ",TEX///$Y\subset\mathbb{G}(k,\mathbb{P}^n)$///," by computing the Fano variety of ",TEX///$k$///,"-planes contained in ",TEX///$W$///,"."},
EXAMPLE {"Fano(1,W) -- variety of lines contained in W","assert(oo == Y)"},
SeeAlso => {(plucker,Ideal),(Fano,ZZ,Ideal),(symbol %,MultiprojectiveVariety,MultiprojectiveVariety)}}

document {
Key => {ambientVariety,(ambientVariety,MultiprojectiveVariety)},
Headline => "the ambient variety of a projective subvariety",
Usage => "ambientVariety X",
Inputs => {"X" => MultiprojectiveVariety => {"a ",TO2{(symbol %,MultiprojectiveVariety,MultiprojectiveVariety),"subvariety"}," of another ",TO2{MultiprojectiveVariety,"variety"}," ",TT "Y"}},
Outputs => {MultiprojectiveVariety => {"the ambient variety ",TT "Y"}},
EXAMPLE {"X = point PP_(ZZ/65521)^3;", "Y = random({1},X);", "X % Y", "ambientVariety X", "ambient X"},
SeeAlso => {(symbol %,MultiprojectiveVariety,MultiprojectiveVariety),(ambient,MultiprojectiveVariety)}}

document {Key => {GrassmannianVariety},
Headline => "the class of all Grassmannians of linear subspaces of projective spaces",
PARA{"Objects of this type are created by ",TO GG,"."},
SeeAlso => {GG,(GG,ZZ,RationalMap),schubertCycle,cycleClass,(Fano,ZZ,EmbeddedProjectiveVariety),(tangentialChowForm,EmbeddedProjectiveVariety,ZZ)}}

document {
Key => {GG,(GG,ZZ,EmbeddedProjectiveVariety),(GG,ZZ,ZZ),(GG,Ring,ZZ,ZZ),(GG,Ring),(GG,EmbeddedProjectiveVariety)},
Headline => "the Grassmannian of k-dimensional linear subspaces of an n-dimensional projective space",
Usage => "GG(k,PP_K^n)
GG_K(k,n)
GG Grass(k,n,K,Variable=>\"x\")",
Inputs => {"k" => ZZ, "P" => EmbeddedProjectiveVariety => {"a projective space of dimension ",TEX///$n$///}},
Outputs => {GrassmannianVariety => {"which parametrizes the ", TEX///$k$///, "-dimensional subspaces of ", TEX///$\mathbb{P}^n$///}},
EXAMPLE {"GG(2,PP_QQ^5)","describe oo"},
SeeAlso => {(GG,ZZ,RationalMap)}}

document {Key => {(GG,ZZ,RationalMap),(GG,ZZ,LegacyRationalMap)},
Headline => "induced automorphism of the Grassmannian",
Usage => "GG(k,f)",
Inputs => {"k" => ZZ => {"to indicate the Grassmannian ", TO GG, TEX///$(k,n)$///, " of ", TEX///$k$///, "-dimensional subspaces of ", TEX///$\mathbb{P}^n$///},
           "f" => RationalMap => {"an automorphism of ", TEX///$\mathbb{P}^n$///}},
Outputs => {RationalMap => {"the induced automorphism of ", TO GG, TEX///$(k,n)$///}},
EXAMPLE {"K = ZZ/33331;", "f = random 1_(PP_K^4);", "show f", "F = GG(1,f);", "show F", "assert(F^-1 == GG(1,f^-1))"},
SeeAlso => {GG}}

document {Key => {cycleClass,(cycleClass,EmbeddedProjectiveVariety)},
Headline => "determine the expression of the class of a cycle as a linear combination of Schubert classes",
Usage => "cycleClass C",
Inputs => {"C" => EmbeddedProjectiveVariety => {"a ",TO2{(symbol %,MultiprojectiveVariety,MultiprojectiveVariety),"subvariety"}," of ", TO GG, TEX///$(k, n)$///, " representing a cycle of pure codimension ", TEX///$m$///, " in the Grassmannian of ", TEX///$k$///, "-dimensional subspaces of ", TEX///$\mathbb{P}^n$///}},
Outputs => {RingElement => {"the expression of the class of the cycle as a linear combination of Schubert classes"}},
PARA{"For the general theory on Chow rings of Grassmannians, see e.g. the book ", HREF{"https://scholar.harvard.edu/files/joeharris/files/000-final-3264.pdf", "3264 & All That - Intersection Theory in Algebraic Geometry"}, ", by D. Eisenbud and J. Harris."},
EXAMPLE {"G = GG(ZZ/33331,2,5);", "C = schubertCycle({3,2,1},G);", "cycleClass C", "C' = C + schubertCycle({2,2,2},G);", "cycleClass C'"},
SeeAlso => {schubertCycle}}

document {Key => {schubertCycle,(schubertCycle,VisibleList,GrassmannianVariety),[schubertCycle,Standard]},
Headline => "take a random Schubert cycle",
Usage => "schubertCycle(a,G)",
Inputs => {"a" => VisibleList => {"a list of integers ", TEX///$a = (a_0,\ldots,a_k)$///, " with ", TEX///$n-k\geq a_0 \geq \cdots \geq a_k \geq 0$///}, "G" => GrassmannianVariety => {"which parametrizes the ", TEX///$k$///, "-dimensional subspaces of ", TEX///$\mathbb{P}^n$///}},
Outputs => {EmbeddedProjectiveVariety => {"the Schubert cycle ", TEX///$\Sigma_a(\mathcal P)\subset\mathbb{G}(k,n)$///, " associated to a random complete flag ", TEX///$\mathcal P$///, " of nested projective subspace ", TEX///$\emptyset\subset P_0\subset \cdots \subset P_{n-1} \subset P_{n} = \mathbb{P}^n$///, " with ", TEX///$dim(P_i)=i$///}},
PARA{"For the general theory, see e.g. the book ", HREF{"https://scholar.harvard.edu/files/joeharris/files/000-final-3264.pdf", "3264 & All That - Intersection Theory in Algebraic Geometry"}, ", by D. Eisenbud and J. Harris."},
EXAMPLE {"G = GG(ZZ/33331,1,5);", "S = schubertCycle({2,1},G)", "cycleClass S"},
SeeAlso => {cycleClass}}

document {Key => {(rationalMap,MultiprojectiveVariety,Tally), (rationalMap,MultiprojectiveVariety,Tally,List), (rationalMap,EmbeddedProjectiveVariety,Tally,ZZ)},
Headline => "rational map defined by an effective divisor",
Usage => "rationalMap(X,D)",
Inputs => {"X" => MultiprojectiveVariety, "D" => Tally => {"a multiset of pure codimension 1 ",TO2{(symbol %,MultiprojectiveVariety,MultiprojectiveVariety),"subschemes"}," of ",TEX///$X$///," with no embedded components; so that ",TT"D"," is interpreted as an effective divisor on ",TEX///$X$///}},
Outputs => {RationalMap => {"the rational map defined by the complete linear system ",TEX///$|D|$///}},
PARA{"In the example below, we take a smooth complete intersection ",TEX///$X\subset\mathbb{P}^5$///," of three quadrics containing a conic ",TEX///$C\subset\mathbb{P}^5$///,". Then we calculate the map defined by the linear system ",TEX///$|2H+C|$///,", where ",TEX///$H$///," is the hyperplane section class of ",TEX///$X$///,"."},
EXAMPLE {"P5 = PP_(ZZ/65521)^5;", "C = random({{2},3:{1}},0_P5);", "X = random({3:{2}},C);", "H = random(1,0_X); -- it's interpreted as X * H", "D = tally {H, H, C}", "phi = rationalMap(X,D)", "assert(phi == rationalMap(X,tally {X*H, X*H, C}))"},
PARA{"This function is based internally on the function ",TO (legacyRationalMap,Ring,Tally),", provided by the package ",TO Cremona,"."},
SeeAlso => {(legacyRationalMap,Ring,Tally),(symbol SPACE,RAT,Tally)}}

document {Key => {(forceImage,RationalMap,MultiprojectiveVariety),(forceImage,RationalMap,ZZ)},
Headline => "declare which is the image of a multi-rational map",
Usage => "forceImage(Phi,Y)",
Inputs => {"Phi" => RationalMap, "Y" => MultiprojectiveVariety},
Outputs => {Nothing => {TO null}},
PARA{"This method allows to inform the system about the image of a given multi-rational map without performing any computation. In particular, this can be used to declare that a rational map is dominant."},
EXAMPLE {///Phi = rationalMap {minors(3,(PP_(ZZ/65521)([6],2)).matrix)};///, "Y = image(Phi,2)", "forceImage(Phi,Y)", "image Phi", ///Psi = rationalMap({minors(3,(PP_(ZZ/65521)([6],2)).matrix)},Dominant=>2);///, "forceImage(Psi,target Psi)", "Psi;"},
Caveat => {"If the declaration is false, nonsensical answers may result."},
SeeAlso => {(image,RationalMap),(forceImage,LegacyRationalMap,Ideal)}}

document {Key => {RAT},
Headline => "the hom-sets of rational maps between two multi-projective varieties",
PARA{"Objects of this type are created by ",TO2{(Hom,MultiprojectiveVariety,MultiprojectiveVariety),"Hom"},"."},
SeeAlso => {(Hom,MultiprojectiveVariety,MultiprojectiveVariety),(symbol SPACE,RAT,List)}}

document {Key => {(Hom,MultiprojectiveVariety,MultiprojectiveVariety),(Hom,Nothing,MultiprojectiveVariety),(Hom,MultiprojectiveVariety,Nothing),(Hom,Nothing,Nothing),(Hom,MultiprojectiveVariety,Symbol),(Hom,Nothing,Symbol)},
Headline => "get the hom-set of rational maps between two multi-projective varieties",
Usage => "Hom(X,Y)",
Inputs => {"X" => MultiprojectiveVariety, "Y" => MultiprojectiveVariety},
Outputs => {RAT => {"the hom-set of ",TO2{RationalMap,"rational maps"}," from ",TT"X"," to ",TT"Y"}},
EXAMPLE {
"K = ZZ/3;",
"X = random({1,1},0_(PP_K^{1,1}));",
"Y = PP_K^{2,1,3};",
"Hom(X,Y)"},
PARA {"Some or all of the arguments may be omitted."},
EXAMPLE {
"Hom(X,)",
"Hom(,Y)",
"Hom(,)"},
PARA {"We can also form hom-sets of dominant rational maps."},
EXAMPLE {
"Hom(X,Dominant)",
"Hom(,Dominant)"},
SeeAlso => {(symbol SPACE,RAT,List)}}

document {Key => {(symbol SPACE,RAT,List)},
Headline => "define a multi-rational map",
Usage => "H {F1,F2,...}
check H {F1,F2,...}",
Inputs => {RAT => "H" => {"the hom-set of rational maps between two ",TO2{MultiprojectiveVariety,"multi-projective varieties"}," ",TT"X"," and ",TT"Y"},
List => "F" => {"a list of homogeneous row matrices over the ring of ",TT"X"," of lengths compatible with the ",TO2{(shape,MultiprojectiveVariety),"shape"}," of ",TT"Y"," (these matrices can be replaced by the lists of their entries)"}},
Outputs => {RationalMap => {"the map from ",TT"X"," to ",TT"Y"," defined on coordinates by sending a point ",TT"p"," to the point ",TT"(F1(p),F2(p),...)"}},
PARA{"This is the recommended way of constructing multi-rational maps: source and target are given explicitly, and there is no need to pass through the ",TO2{LegacyRationalMap,"legacy rational maps"}," used by the function ",TO2{(rationalMap,List,MultiprojectiveVariety),"rationalMap"},"."},
EXAMPLE {
"R = ring PP_(ZZ/3)^{1,2};",
"F = {apply(2,i -> random({1,1},R)), apply(4,i -> random({0,1},R)), apply(3,i -> random({1,0},R))}",
"H = Hom(PP_(ZZ/3)^{1,2},PP_(ZZ/3)^{1,3,2})",
"f = H F;",
"show f"},
PARA{"The following equality is satisfied for every ",TO2{RationalMap,"rational map"}," ",TT"f","."},
EXAMPLE {"assert( f == (Hom(source f,target f)) entries f )"},
PARA{"Here it is shown how to make a dominant rational map."},
EXAMPLE {"H' = Hom(PP_(ZZ/3)^{1,2},Dominant);", "H' F", "assert(image oo == target oo)"},
SeeAlso => {(Hom,MultiprojectiveVariety,MultiprojectiveVariety),(symbol SPACE,RAT,MultiprojectiveVariety),(symbol SPACE,RAT,Tally),(entries,RationalMap)}}

document {Key => {(symbol SPACE,RAT,Tally)},
Headline => "rational map defined by an effective divisor",
Usage => "H D
check H D",
Inputs => {"H" => RAT => {"the hom-set of rational maps between two varieties ",TT"X"," and ",TT"Y"}, "D" => Tally => {"a multiset of pure codimension 1 ",TO2{(symbol %,MultiprojectiveVariety,MultiprojectiveVariety),"subschemes"}," of ",TEX///$X$///," with no embedded components; so that ",TT"D"," is interpreted as an effective divisor on ",TEX///$X$///}},
Outputs => {RationalMap => {"the rational map defined by the complete linear system ",TEX///$|D|$///}},
PARA{"This is another way of calling ",TO(rationalMap,MultiprojectiveVariety,Tally),"."},
EXAMPLE {
"X = random(3,0_(PP_(ZZ/5)^2));",
"Y = PP_(ZZ/5)^4;",
"H = Hom(X,Y);",
"D = tally toList(5:point X)",
"H D",
"show oo"},
SeeAlso => {(Hom,MultiprojectiveVariety,MultiprojectiveVariety),(rationalMap,MultiprojectiveVariety,Tally),(symbol SPACE,RAT,MultiprojectiveVariety)}}

document {Key => {(symbol SPACE,RAT,MultiprojectiveVariety),(symbol SPACE,RAT,Sequence)},
Headline => "rational map defined by a linear system of hypersurfaces through a variety",
Usage => "H(Z,d,m)
H(Z,d)
H(Z)",
Inputs => {{"the hom-set of rational maps between two varieties ",TT"X"," and ",TT"Y"}, "Z" => {"a ",TO2{(symbol %,MultiprojectiveVariety,MultiprojectiveVariety),"subvariety"}," of ",TEX///$X$///,"; ",TT"d"," is a (multi-)degree and ",TT"e"," is a multiplicity (by default, ",TT"e=1"," and ",TT"d"," is the maximum degree of the generators)"}},
Outputs => {RationalMap => {"the map ",TEX///$X\dashrightarrow Y$///," defined by the linear system of hypersurfaces of degree ",TEX///$d$///, " having points of multiplicity ",TEX///$e$///," along ",TEX///$Z$///}},
PARA{"This is another way of calling the method ",TO2{"shortcuts",///(rationalMap,MultiprojectiveVariety,List,ZZ)///},"."},
EXAMPLE {
"X = random(3,0_(PP_(ZZ/17)^2));",
"Y = PP_(ZZ/17)^4;",
"H = Hom(X,Y);",
"Z = point X + point X;",
"H(Z,3,2) -- map defined by the cubics with double points along Z",
"show oo"},
PARA {"As always, you can invoke the functions ",TO2{(check,RationalMap),"check"}," and ",TO2{(isWellDefined,RationalMap),"isWellDefined"}," to check if the map is valid."},
EXAMPLE {
"X = PP_(ZZ/17)^{1,1};",
"H = Hom(X,image segreEmbedding X);",
"check H(0_X,{1,1}) -- Segre embedding of X",
"show oo"},
SeeAlso => {(Hom,MultiprojectiveVariety,MultiprojectiveVariety),"shortcuts",(legacyRationalMap,Ideal,ZZ,ZZ)}}

document {Key => {(member,RationalMap,RAT)},
Headline => "test membership in a hom-set of rational maps",
Usage => "member(Phi,H)",
Inputs => {RationalMap => "Phi", RAT => "H"},
Outputs => {Boolean => {"whether ",TT"Phi"," is in the hom-set ",TT"H"}},
EXAMPLE {"s = segreEmbedding PP_(ZZ/13)^{1,2};",
"(X,Y) = (source s,target s);",
"member(s,Hom(X,Y))",
"member(s,Hom(X ** X,Y))",
"member(s,Hom(X,))",
"member(s,Hom(,))",
"assert(o3 and (not o4) and o5 and o6)"},
SeeAlso => {(Hom,MultiprojectiveVariety,MultiprojectiveVariety)}}

document {Key => {(symbol @@,RationalMap,RationalMap),(symbol @@,RationalMap,ZZ)},
Headline => "virtual composition of multi-rational maps",
Usage => "Phi @@ Psi",
Inputs => {
RationalMap => "Phi" => {TEX///$X \dashrightarrow Y$///},
RationalMap => "Psi" => {TEX///$Y \dashrightarrow Z$///}},
Outputs => {
RationalMap => {TEX///$X \dashrightarrow Z$///, ", the virtual composition of ",TT"Phi"," and ",TT"Psi"}},
PARA{TT"Phi @@ Psi"," represents the composition of ",TT"Phi"," and ",TT"Psi"," without computing its defining polynomials. Some operations can be performed directly on the resulting virtual composition; for example, if ",TT"W"," is a subvariety of its source and ",TT"Z"," is a subvariety of its target, then ",TT"(Phi @@ Psi) W"," and ",TT"(Phi @@ Psi)^* Z"," compute, factor by factor, the direct image of ",TT"W"," and the inverse image of ",TT"Z","; in special position the results may differ from those obtained from the materialized composition. The virtual composition can be materialized using ",TT"value","."},
PARA{"An ordinary multi-rational map can be virtualized by virtually composing it with the identity, as in ",TT"Phi @@ 1",". This makes it possible to construct a virtual inverse using ",TT"inverse(Phi @@ 1)"," (when no concrete inverse is already known)."},
EXAMPLE {
"S = PP_(ZZ/65521)^(2,2);",
"f = parametrize S;",
"g = rationalMap((point S)%S);",
"f @@ g",
"image(f @@ g)",
"assert(image value(f @@ g) == oo)",
"f @@ 1",
"inverse(f @@ 1)"},
SeeAlso => {(symbol *,RationalMap,RationalMap)}}

document {Key => {quadricFibration, (quadricFibration,RationalMap), [quadricFibration,Verify], QuadricFibration, (discriminant,QuadricFibration), (discriminant,QuadricFibration,Boolean)},
Headline => "quadric fibrations and their discriminant loci",
Usage => "q = quadricFibration h"|newline|"discriminant q",
Inputs => {"h" => RationalMap => {"a rational map to a projective space whose general fiber is a quadric, that is, a variety of degree 2 (for instance, a pair of points, a conic, or a quadric surface)"}},
Outputs => {"q" => QuadricFibration => {"the map ",TT"h"," regarded as a quadric fibration"}},
PARA{"An object of the class ",TO QuadricFibration," is a ",TO2{RationalMap,"rational map"}," whose general fiber is a quadric, so that all the functions for rational maps apply to it. In addition, ",TT"discriminant q"," returns the discriminant locus of ",TT"q",", that is, the closure of the set of points of the target over which the fiber is a singular quadric; ",TT"discriminant(q,false)"," does the same without printing any message."},
PARA{"The discriminant locus is computed from the generic fiber of ",TT"q",", that is, the fiber over the generic point of the target, which is defined over the field of rational functions of the target. In its linear span, this fiber is a quadric hypersurface, and the determinant of the symmetric matrix of its equation defines a hypersurface of the target. Unless this hypersurface is finite, each of its components is kept only if the fiber over a random point of it is singular. The result is stored in the cache of ",TT"q","."},
PARA{"With the option ",TT"Verify=>true"," (the default), it is checked that the target of ",TT"h"," is a projective space and that the fiber over a random point has degree 2."},
PARA{"In the example below, ",TT"q"," is the conic bundle structure of a cubic threefold containing a line, given by the projection from the line; its discriminant locus is a plane quintic curve. Similarly, the projection from a plane contained in a cubic fourfold is a quadric surface fibration over ",TEX///$\mathbb{P}^2$///," whose discriminant locus is a plane sextic curve."},
EXAMPLE {"L = linearSpan {point PP_(ZZ/65521)^4, point PP_(ZZ/65521)^4}; -- a line in PP^4", "X = random(3,L); -- a cubic threefold containing L", "q = quadricFibration rationalMap(L%X,1)", "q^* point target q", "D = discriminant q", "assert(dim D == 1 and degree D == 5)"},
SeeAlso => {(rationalMap,MultiprojectiveVariety,ZZ), (symbol ^**,RationalMap,MultiprojectiveVariety), projectionMaps}}

undocumented {
(expression,MultiprojectiveVariety),
(net,MultiprojectiveVariety),
(texMath,MultiprojectiveVariety),
(toString,MultiprojectiveVariety),
(point,MultiprojectiveVariety,Boolean), -- Intended for internal use only
(point,MultiprojectiveVariety,VisibleList),
(point,WeightedProjectiveVariety),
(point,WeightedProjectiveVariety,VisibleList),
(euler,MultiprojectiveVariety,Option),
(singularLocus,EmbeddedProjectiveVariety,Option),
(symbol *,ZZ,MultiprojectiveVariety), -- hidden to the user, since it returns non-reduced varieties
(symbol _,MultiprojectiveVariety,MultiprojectiveVariety), -- this returns a new type which is too rudimentary yet
(projectiveVariety,List,MultiprojectiveVariety),(projectiveVariety,ZZ,MultiprojectiveVariety),
(tangentialChowForm,EmbeddedProjectiveVariety,ZZ,ZZ),
(degree,WeightedProjectiveVariety),
(segre,WeightedProjectiveVariety),
(expression,RationalMap),
(net,RationalMap),
(texMath,RationalMap),
(toString,RationalMap),
(multidegree,RationalMap,RationalMap), --  Intended for internal use only
(multidegree,Nothing,RationalMap),
(toLegacyRationalMap,RationalMap,Boolean), -- Intended for internal use only
(source,RationalMap,RationalMap), -- Intended for internal use only
(symbol ^^,RationalMap,MultiprojectiveVariety), -- Intended for internal use only
(inverse,RationalMap,Option),
(inverse2,RationalMap,Option),
(symbol ?,MultiprojectiveVariety,MultiprojectiveVariety),
(Fano,EmbeddedProjectiveVariety,Option),
(Fano,ZZ,EmbeddedProjectiveVariety,Option),
(image,RationalMap,ZZ),(image,ZZ,RationalMap), -- This is dangerous because the defining ideal may not be saturated
(image,RationalMap,String),
(matrix,RationalMap),
(random,RationalMap),
(forceInverseMap,RationalMap,RationalMap), -- to be improved
(expression,RAT),
(net,RAT),
(texMath,RAT),
(toString,RAT)
}

---------------
---- Tests ----
---------------

TEST ///
K = ZZ/333331, R = K[x_0..x_5];
f = legacyRationalMap for i to 2 list random(1,R);
g = legacyRationalMap for i to 2 list random(1,R);
Phi = rationalMap {f,g};
assert(degree Phi == 0 and multidegree Phi == {1, 2, 4, 6, 6, 0});
assert (apply(decompose baseLocus Phi,o -> ?ideal o) == {"plane in PP^5","plane in PP^5"});
X = random(3,baseLocus Phi);
assert(? X == "cubic hypersurface in PP^5" and ? ideal X == "smooth cubic hypersurface in PP^5" and isSubset(baseLocus Phi,X));
singularLocus X;
assert(? X == ? ideal X)
Phi = Phi|X;
assert(image Phi == target Phi and degree Phi == 1 and multidegree Phi == {3, 6, 10, 12, 6});
inverse(Phi,Verify=>true);
assert(Phi * (inverse Phi) == 1 and (inverse Phi) * Phi == 1);
B = baseLocus inverse Phi;
assert(dim B == 2 and degree B == 14 and dim singularLocus B == -1 and degrees B == {({1,2},1),({2,1},1)});
(p1,p2) = graph Phi;
assert((multidegree p1, multidegree p2) == ({141, 63, 25, 9, 3}, {141, 78, 40, 18, 6}));
inverse(p1,Verify=>true);
assert(p1 * (inverse p1) == 1 and (inverse p1) * p1 == 1);
inverse(p2,Verify=>true);
assert(p2 * (inverse p2) == 1 and (inverse p2) * p2 == 1);
assert((multidegree inverse p1, multidegree inverse p2) == (reverse {141, 63, 25, 9, 3}, reverse {141, 78, 40, 18, 6}));
assert((inverse p2) * p1 == inverse Phi and isMorphism p2 and (not isIsomorphism p2));
assert(baseLocus Phi == baseLocus inverse p1);
E = p1^* (baseLocus Phi);
assert((dim E, degree E) == (3,48));
h = first graph p2
assert((degree source h, degree target h) == (771, 141));
///

TEST (///
netForTest = net("rational map between projective varieties
represented by 2 tuples of homogeneous polynomials of degrees ((0,1,0),(0,0,1))
source variety: threefold in PP^3 x PP^2 x PP^4 cut out by 12 hypersurfaces of multi-degrees (0,0,2)^1 (0,1,1)^2 (1,0,1)^7 (1,1,0)^2 
target variety: complete intersection in PP^2 x PP^4 of type (0,2)^1 (1,1)^2 
base locus: empty subscheme of PP^3 x PP^2 x PP^4
dominance: true
multidegree: {66, 46, 31, 20}
degree: 1
degree sequence (map 1/2): [(0,1,0), (0,0,2), (1,0,1), (2,0,0)]
degree sequence (map 2/2): [(0,0,1), (2,0,0)]
coefficient ring: ZZ/300007");
texForTest = /// | "///" | ///\begin{aligned}&\text{rational map between projective varieties}
\\&\text{represented by }2\text{ tuples of homogeneous polynomials of degrees }\left(\left(0,\,1,\,0\right),\,\left(0,\,0,\,1\right)\right)
\\&\text{source variety: }\text{threefold}\text{ in }\mathbb{P}^{3}\times\mathbb{P}^{2}\times\mathbb{P}^{4}\text{ cut out by }12\text{ hypersurfaces of multi-degrees }{\left(0,\,0,\,2\right)}^{1}\ {\left(0,\,1,\,1\right)}^{2}\ {\left(1,\,0,\,1\right)}^{7}\ {\left(1,\,1,\,0\right)}^{2}\ 
\\&\text{target variety: }\text{complete intersection}\text{ in }\mathbb{P}^{2}\times\mathbb{P}^{4}\text{ of type }{\left(0,\,2\right)}^{1}\ {\left(1,\,1\right)}^{2}\ 
\\&\text{base locus: }\emptyset \subseteq \mathbb{P}^{3}\times\mathbb{P}^{2}\times\mathbb{P}^{4}
\\&\text{dominance: }\texttt{true}
\\&\text{multidegree: }\left\{66,\:46,\:31,\:20\right\}
\\&\text{degree: }1
\\&\text{degree sequence (map 1/2): }\left[\left(0,\,1,\,0\right),\,\left(0,\,0,\,2\right),\,\left(1,\,0,\,1\right),\,\left(2,\,0,\,0\right)\right]
\\&\text{degree sequence (map 2/2): }\left[\left(0,\,0,\,1\right),\,\left(2,\,0,\,0\right)\right]
\\&\text{coefficient ring: }\frac{{\mathbb Z}}{300\,007}\end{aligned}/// | "///" | ///;
R = ZZ/300007[x_0..x_3];
C3 = ideal(x_2^2-x_1*x_3,x_1*x_2-x_0*x_3,x_1^2-x_0*x_2);
C2 = ideal(x_1^2-x_0*x_2,x_3);
Phi = last graph rationalMap {legacyRationalMap C3,legacyRationalMap C2};
Phi = rationalMap(Phi,image Phi);
-- assert(multidegree(,Phi) == {66, 46, 31, 20}) -- too long time
assert(multidegree(3,Phi) == 66 and multidegree(2,Phi) == 46);
assert(multidegree Phi == {66, 46, 31, 20})
assert(degree(Phi,Strategy=>"random point") == 1 and degree Phi == 1)
assert(Phi * inverse Phi == 1 and Phi^-1 * Phi == 1)
assert(net describe Phi == netForTest);
assert(texMath describe Phi == texForTest);
///)

TEST ///
R = ZZ/300007[x_0..x_3];
C3 = ideal(x_2^2-x_1*x_3,x_1*x_2-x_0*x_3,x_1^2-x_0*x_2);
C2 = ideal(x_1^2-x_0*x_2,x_3);
Phi = last graph rationalMap({C3,C2},Dominant=>true);
Y = target Phi;
Z = {target Phi, random({1,1},0_Y), random({{1,1},{1,1}},0_Y), random({{1,1},{1,1},{1,1}},0_Y),
     point Y,(point target Phi) + (point target Phi) + (point target Phi)}
W = apply(Z,z -> Phi^* z);
assert(apply(W,w -> (dim w,degree w)) == {(3, 66), (2, 46), (1, 31), (0, 20), (0,1), (0,3)})
assert(W_5 == Phi^** (last Z))
Psi = check rationalMap({legacyRationalMap matrix(2,first factor Phi),legacyRationalMap matrix(1,last factor Phi)},target Phi);
assert(apply(factor Phi,f -> first degrees ideal matrix f) == {{0, 1, 0}, {0, 0, 1}})
assert(apply(factor Psi,f -> first degrees ideal matrix f) == {{1, 0, 1}, {2, 0, 0}})
assert(Phi == Psi and inverse Phi == inverse Psi and source graph Phi == source graph Psi)
W' = apply(Z,z -> Psi^* z);
assert(W == W')
assert(apply(factor Psi,f -> first degrees ideal matrix f) == {{1, 0, 1}, {2, 0, 0}})
///

TEST ///
ringP4 := ZZ/300007[a..e];
f = legacyRationalMap minors(2,matrix {{a,b,c,d},{b,c,d,e}});
g = legacyRationalMap(minors(2,matrix{{a,b,c},{b,c,d}}) + ideal e);
Phi = rationalMap {f,g};
Phi = rationalMap(Phi,image Phi);
Psi = inverse(Phi,Verify=>true);
assert(Phi * Psi == 1 and Psi * Phi == 1)
(F,G) = graph Phi;
F' = inverse(F,Verify=>true);
assert(F * F' == 1 and F' * F == 1 and F * Phi == G and G * Phi^-1 == F and F' * G == Phi)
G' = inverse(G,Verify=>true);
assert(G * G' == 1 and G' * G == 1 and G' * F == Phi^-1)
///

TEST /// -- inverses of constant maps
PP (ZZ/3333331)
Phi = parametrize point PP^(1,4);
inverse(Phi,Verify=>4)
Psi = Phi||Phi
inverse(Psi,Verify=>4)
Psi' = Phi||(inverse Phi)
inverse(Psi',Verify=>4)
Eta = rationalMap(PP^(1,4),Dominant=>true)
Eta' = Eta||(parametrize point PP^3)
inverse(Eta',Verify=>4)
Eta'' = Eta||(Eta||(point target Eta));
inverse(Eta'',Verify=>4)
///

TEST///
Phi = last graph rationalMap projectiveVariety({1},{4},ZZ/300007);
assert(multidegree(,Phi) == multidegree Phi)
assert(projectiveDegrees Phi == multidegree Phi)
assert(degree(Phi,Strategy=>"random point") == 1)
R = ZZ/33331[x_0..x_4];
Phi = (last graph rationalMap legacyRationalMap transpose jacobian(-x_2^3+2*x_1*x_2*x_3-x_0*x_3^2-x_1^2*x_4+x_0*x_2*x_4))||projectiveVariety ideal(random(2,R));
assert(net(? source Phi) == "threefold in PP^4 x PP^4 cut out by 13 hypersurfaces of multi-degrees (0,2)^1 (1,1)^3 (2,1)^8 (4,0)^1 ")
assert(texMath(? source Phi) == "\\text{threefold}\\text{ in }\\mathbb{P}^{4}\\times\\mathbb{P}^{4}\\text{ cut out by }13\\text{ hypersurfaces of multi-degrees }{\\left(0,\\,2\\right)}^{1}\\ {\\left(1,\\,1\\right)}^{3}\\ {\\left(2,\\,1\\right)}^{8}\\ {\\left(4,\\,0\\right)}^{1}\\ ")
assert(net(? target Phi) == "quadric hypersurface in PP^4")
assert(texMath(? target Phi) == "\\text{quadric hypersurface}\\text{ in }\\mathbb{P}^{4}")
assert(degree(Phi,Strategy=>"random point") == 2)
assert(degree(Phi,Strategy=>"0-th projective degree") == 2)
assert(degree Phi == 2)
assert(degreeMap Phi == 2)
///

TEST ///
z = gens ring projectiveVariety({3},ZZ/41)
phi = rationalMap legacyRationalMap toMap minors(3,matrix{{-z_1,z_0,-z_1^2+z_0*z_3},{z_0,z_1,z_0^2-z_1*z_2},{0,z_2,z_0*z_1-z_1*z_3},{0,z_3,-z_0*z_1+z_0*z_2}})
time G := source graph phi;
time Gs := source graph(clean phi,BlowUpStrategy=>"Syzygies");
time Gk := source graph(clean phi,BlowUpStrategy=>"Koszul");
assert(G == Gs and Gs == Gk);
psi = inverse phi;
assert(phi * psi == 1 and psi * phi == 1);

phi' = phi|(1_(source phi));
phi' = rationalMap(phi',image phi');
time G' := source graph phi';
time Gs' := source graph(clean phi',BlowUpStrategy=>"Syzygies");
time Gk' := source graph(clean phi',BlowUpStrategy=>"Koszul");
assert(G' == Gs' and Gs' == Gk');
psi' = inverse phi';
assert(phi' * psi' == 1 and psi' * phi' == 1);

phi'' = last graph phi;
time G'' := source graph phi'';
time Gs'' := source graph(clean phi'',BlowUpStrategy=>"Syzygies");
time Gk'' := source graph(clean phi'',BlowUpStrategy=>"Koszul");
assert(G'' == Gs'' and Gs'' == Gk'');
psi'' = inverse phi'';
assert(phi'' * psi'' == 1 and psi'' * phi'' == 1);
///

TEST /// -- product must be strict associative
K = ZZ/333331;
X = projectiveVariety({1,1},{2,3},K);
Y = random({3},projectiveVariety(2,2,K));
Z = ⋃ {point X,point X,point X};
W = projectiveVariety(1,3,K);
assert((X ** Y) ** Z === X ** (Y ** Z))
assert((∏ {X,Y,Z}) ** W === X ** ∏ {Y,Z,W} and X ** ∏ {Y,Z,W} === (X ** Y) ** (Z ** W))
///

TEST /// -- some cache tests
K = ZZ/333331;
I = trim kernel veronese(1,4,K)
X = projectiveVariety I
assert(X === projectiveVariety I)
assert(I.cache#"multiprojectiveVariety" === X)
assert(I.cache#"isMultisaturated" === true)
R = (ring I)/I;
assert(X === projectiveVariety R)

R = quotient trim kernel veronese(2,2,K)
X = projectiveVariety R
assert(X === projectiveVariety ideal R)
assert(R#"multiprojectiveVariety" === X)
assert((ideal X).cache#"isMultisaturated" === true)

I' = trim ideal image basis(3,I);
X' = projectiveVariety(I',Saturate=>false);
assert(ideal X' === I')
assert(not I'.cache#?"isMultisaturated")
R' = (ring I)/I';
assert(try projectiveVariety R' then false else true)
assert(try projectiveVariety(R',Saturate=>false) then false else true)
R'' = (ring I)/trim ideal image basis(3,I);
assert(try projectiveVariety(R'',Saturate=>false) then true else false)
assert(try projectiveVariety R'' then true else false)

I = trim kernel veronese(1,5,K);
J = trim kernel veronese(1,5,K);
assert(I === J);
R = quotient I; S = quotient J;
assert(R =!= S);
X = projectiveVariety I;
assert(X === projectiveVariety R)
Y = projectiveVariety J;
assert(Y === projectiveVariety S)
assert(X == Y and ideal X === ideal Y and ring X === R and ring Y === S and X =!= Y)
assert(X^2 === X ** Y and X ** Y === Y^2)

I = trim kernel veronese(1,5,K);
J = trim kernel veronese(1,5,K);
R = quotient I; S = quotient J;
assert(R =!= S);
X = projectiveVariety I;
X#"ringVariety" = S;
assert(try projectiveVariety R then false else true)
///

TEST /// -- random points in char 0 and sorts
p = for i to 5 list point projectiveVariety({2,3},QQ);
P = reverse for i from 1 to 5 list sum take(p,i);
assert(apply(P,degree) == {5,4,3,2,1} and apply(sort P,degree) == {1,2,3,4,5})
p = for i to 6 list point projectiveVariety({2},{3},QQ);
P = reverse for i from 1 to 6 list sum take(p,i);
assert(apply(P,degree) == {6,5,4,3,2,1} and apply(sort P,degree) == {1,2,3,4,5,6})
T = tangentSpace(projectiveVariety({3},{2},QQ),point projectiveVariety({3},{2},QQ));
p = for i to 7 list point T;
P = reverse for i from 1 to 7 list sum take(p,i);
assert(apply(P,degree) == {7,6,5,4,3,2,1} and apply(sort P,degree) == {1,2,3,4,5,6,7})
///

TEST /// -- projective join
X = PP_(ZZ/333331)^(2,2);
Y = X ++ X;
assert(codim Y == 1 and degree Y == 3 and singularLocus Y == X)
U = for i to 3 list point PP^7;
assert(linearSpan U == fold(U,(x,y)->x++y))
///

TEST /// -- inverse2
Phi = last graph rationalMap quadroQuadricCremonaTransformation(11,1,ZZ/65521);
Psi = inverse2 Phi;
Phi' = clean Phi;
Psi' = inverse Phi';
assert(Psi == Psi' and Phi * Psi == 1)
///

TEST ///
checkIso = (X,Y) -> (
    time phi := X ===> Y;
    assert(source phi === ambient X and target phi === ambient Y and degree phi == 1 and image phi === target phi and phi X == Y and phi^* Y == X);
    assert isSubset(phi point X,Y)
);
K = ZZ/3333331;
X = random({{1},{1},{1},{1}},0_(PP_K^7));
Y = random({{1},{1},{1},{1}},0_(PP_K^7));
checkIso(X,Y)
setRandomSeed 10
X = random(2,0_(PP_K^3));
Y = random(2,0_(PP_K^3));
checkIso(X,Y)
X = random({{2},{1},{1},{1},{1},{1}},0_(PP_K^9));
Y = random({{2},{1},{1},{1},{1},{1}},0_(PP_K^9));
checkIso(X,Y)
setRandomSeed 123
X = random({{2},{1},{1},{1},{1},{1}},0_(PP_K^10));
Y = random({{2},{1},{1},{1},{1},{1}},0_(PP_K^10));
checkIso(X,Y)
///

TEST /// -- parametrizations 1
K = ZZ/65521;
X = projectiveVariety({2,4,1,3},K);
time f = parametrize X;
assert(f * f^-1 == 1 and f^-1 * f == 1)
R = ring X;
Y = projectiveVariety ideal(random({1,0,0,0},R),random({0,1,0,0},R),random({0,1,0,0},R),random({0,0,0,1},R));
time g = parametrize Y;
assert(g * g^-1 == 1 and g^-1 * g == 1)
Z = projectiveVariety ideal(random({1,1,0,0},R),random({0,1,0,0},R),random({0,0,1,0},R),random({0,0,0,1},R),random({0,0,0,1},R));
time h = parametrize Z
assert(h * h^-1 == 1 and h^-1 * h == 1)
///

TEST /// -- parametrizations 2
checkInverseParametrization = X -> (
    f := parametrize X;
    <<f<<endl;
    assert(instance(source f,EmbeddedProjectiveVariety) and source f === ambient source f and dim source f == dim X and target f === X);
    assert(f === parametrize X);
    assert(f#"inverse" =!= null);
    p := point source f;
    assert((f#"inverse") f p == p);
);
checkDegreeParametrization = X -> (
    f := parametrize X;
    <<f<<endl;
    assert(instance(source f,EmbeddedProjectiveVariety) and source f === ambient source f and dim source f == dim X and target f === X);
    assert(f === parametrize X);
    p := point source f;
    assert(f^* f p == p);
);
K = ZZ/333331;
for n from 3 to 5 do for k to n-1 do checkInverseParametrization GG_K(k,n);
checkInverseParametrization GG(QQ,2,4);
GG(QQ,2,4) ===> GG(QQ,1,4)
-- for i in {5,8,14} do checkInverseParametrization baseLocus quadroQuadricCremonaTransformation(i,1,K);
X = random projectiveVariety Grass(1,4,K);
-- checkInverseParametrization X
-- checkDegreeParametrization (X * random(1,0_X))
-- checkDegreeParametrization ((X * random(1,0_X) ** (point PP_K^2)))
-- checkDegreeParametrization (X * random({{1},{1}},0_X))
checkDegreeParametrization ((X * random(1,0_X))**(point PP_K^{2,1}))
Y = random (PP_QQ[2,1])
X = (PP_QQ[2,1])
checkDegreeParametrization X
checkDegreeParametrization Y
X ===> Y
Y = random (PP_QQ[1,1,1])
X = projectiveVariety image segre PP_QQ^{2,1}
checkDegreeParametrization X
checkDegreeParametrization Y
X ===> Y
X = random({{1},{1},{2},{2}},0_(PP_K^9))
checkDegreeParametrization X
X = ⋃ for i to 4 list point PP_K^({2,3,1},{1,2,2})
assert((parametrize X)*(inverse parametrize X) == 1 and (inverse parametrize X)*(parametrize X) == 1)
///

TEST /// -- parametrizations 3
needsPackage "SpecialFanoFourfolds";
debug SpecialFanoFourfolds;
checkInverseParametrization = X -> (
    f := parametrize X;
    <<f<<endl;
    assert(instance(source f,EmbeddedProjectiveVariety) and source f === ambient source f and dim source f == dim X and target f === X);
    assert(f === parametrize X);
    assert(f#"inverse" =!= null);
    p := point source f;
    assert((f#"inverse") f p == p);
);
X = fanoFourfold (12,7);
X#InverseMethod = inverse3;
checkInverseParametrization X
-- X = fanoFourfold (14,8);
-- X#InverseMethod = inverse3;
-- time checkInverseParametrization X
setRandomSeed 0;
X = fanoFourfold (16,9);
X#InverseMethod = inverse3;
time checkInverseParametrization X
-- setRandomSeed 11111;
-- X = fanoFourfold (18,10);
-- X#InverseMethod = inverse3;
-- time checkInverseParametrization X
///

TEST /// -- conormalVariety
K = ZZ/333331;
V = PP_K^(2,2);
W = conormalVariety V;
V' = dual V;
W' = conormalVariety V';
assert(V == image rationalMap first projections W);
assert(V' == image rationalMap last projections W);
assert(V' == image rationalMap first projections W');
assert(V == image rationalMap last projections W');
j := check rationalMap(permute(W,{1,0}),W');
assert(isIsomorphism j);
///

TEST /// -- conversion between LegacyRationalMap and RationalMap
X = random(2,0_(PP_(ZZ/65521)^4));
f = parametrize X;
assert(instance(f,RationalMap) and f#"inverse" =!= null)
assert(inverse f === rationalMap inverse toLegacyRationalMap f)
assert(rationalMap toLegacyRationalMap f === f)
-- assert(inverse toLegacyRationalMap f === toLegacyRationalMap inverse f) -- this fails (28/08/2022)
assert(inverse toLegacyRationalMap f == toLegacyRationalMap inverse f)
assert(rationalMap inverse toLegacyRationalMap f === rationalMap toLegacyRationalMap inverse f)
I = ideal random(2,0_(PP_(ZZ/333331)^4));
g = legacyRationalMap(parametrize I,Dominant=>true);
assert(instance(g,LegacyRationalMap) and g#"inverseRationalMap" === null)
assert(inverse inverse g === g)
assert(toLegacyRationalMap rationalMap g === g)
-- assert(inverse rationalMap g === rationalMap inverse g)  -- this fails (28/08/2022)
assert(inverse rationalMap g == rationalMap inverse g)
assert(toLegacyRationalMap inverse rationalMap g === toLegacyRationalMap rationalMap inverse g)
-- assert(inverse g === toLegacyRationalMap inverse rationalMap g) -- this fails (28/08/2022)
assert(inverse g == toLegacyRationalMap inverse rationalMap g)
-- assert(inverse inverse (inverse rationalMap g) === inverse rationalMap g) -- this fails (28/08/2022)
assert(inverse inverse (inverse rationalMap g) == inverse rationalMap g)
assert(inverse inverse rationalMap g === rationalMap g)
-- assert(toLegacyRationalMap rationalMap g === g) -- this fails (28/08/2022)
assert(toLegacyRationalMap rationalMap g == g)
///

TEST /// -- weighted-projective varieties
K = ZZ/333331;
X = PP_K(2,3,4);
assert(dim X == 2 and degree X == 1 and degree image segreEmbedding X == 6)
p = point X;
assert(dim p == 0 and degree p == 1 and instance(|- p,Array))
Y = random(4,0_X);
assert(dim Y == 1 and degree Y == 4 and degree image segreEmbedding Y == 2)
assert(net(? Y) == "quartic curve in PP(2,3,4)")
assert(texMath(? Y) == "\\text{quartic curve}\\text{ in }\\mathbb{P}\\left(2,\\,3,\\,4\\right)")
assert(net(? image segreEmbedding Y) == "irreducible conic curve in PP^2")
assert(texMath(? image segreEmbedding Y) == "\\text{irreducible conic curve}\\text{ in }\\mathbb{P}^{2}")
psi = legacyRationalMap((gens ideal (2 * point X))|(gens ideal point X));
Psi = rationalMap psi;
debug Cremona
debug MultiprojectiveVarieties
assert(instance(psi,LegacyWeightedHomogeneousRationalMap) and instance(Psi,WeightedRationalMap));
assert(ideal image Psi == image psi and projectiveVariety image psi == image Psi)
p = point source Psi;
assert(p == Psi^* Psi p)
I = ideal point source Psi;
assert(I == psi^* psi I)
Z = random(3,0_(PP_K(3,2,1)))
assert(dim Z == 1 and degree Z == 3);
p = point Z;
assert(isSubset(p,Z) and isPoint (segreEmbedding ambient Z) p and p == (segre ambient Z)^* (segreEmbedding ambient Z) p)
P := PP_K(1,1,2,3)
l = {10,-4,3,7};
p = point_P l;
assert(p == point_(random(3,p)) l)
P = PP_(ZZ/65521)(2,3,1,4,5);
f = inverse parametrize P;
assert(source f === P and degrees ring P === {{2},{3},{1},{4},{5}})
P' = target f;
g = inverse f;
assert(source g === P' and target g === P and degrees ring P' === {{1},{1},{1},{1},{1}})
assert last(q := point P, q == f^* f q and q == g f q)
assert last(q' := point P', q' == g^* g q' and q' == f g q')
assert(g * f == 1)
h = f * g;
assert last(q0 := point P, q0 == h q0)
///

TEST /// -- quadric fibrations
L = linearSpan {point PP_(ZZ/2347)^4, point PP_(ZZ/2347)^4};
X = random(3,L);
f = quadricFibration rationalMap(L_X,1);
assert(dim discriminant f == 1 and degree discriminant f == 5)
C = random(8,0_(PP_(ZZ/65521)(1,1,1,4))); S = random(8,C);
g = quadricFibration rationalMap((0_S)_S,1);
assert(dim discriminant g == 1 and degree discriminant g == 8)
h = quadricFibration rationalMap first projections random({{1,1},{1,1},{1,2}},0_(PP_(ZZ/3331)^{2,3}));
assert(dim discriminant h == 1 and degree discriminant h == 6)
q = quadricFibration first projectionMaps random({0,2},0_(PP_(ZZ/3331)^{1,3}));
assert(instance(discriminant(q,false),EmbeddedProjectiveVariety) and dim discriminant q == -1)
///

TEST /// -- projectionMaps
X = random({1,1},0_(PP_(ZZ/101)^{2,1}));
p = projectionMaps X;
assert(#p == 2 and all(p,m -> instance(m,RationalMap)));
assert(source p_0 === X and source p_1 === X);
assert(dim target p_0 == 2 and dim target p_1 == 1);
///

TEST /// -- intersection of multi-projective varieties
K = ZZ/33331;
p = point PP_K^{2,2};
X = random({1,1},p);
Y = random({2,1},p);
assert(⋂ {X,Y} == X * Y);
assert(isSubset(p,⋂ {X,Y}));
///

TEST /// -- ambientVariety
p = point PP_(ZZ/65521)^3;
Y = random({1},p);
assert(ambientVariety(p % Y) === Y);
///

TEST /// -- sumUp and the ! operator
X = PP_QQ^(1,3);
assert(sumUp X === null and X! === null);
///

TEST /// -- sectionalGenus
assert(sectionalGenus PP_QQ^(1,3) == 0);
assert(sectionalGenus PP_QQ^(1,5) == 0);
assert(sectionalGenus projectiveVariety ideal random(3,0_(PP_QQ^2)) == 1);
///

TEST /// -- degreeSequence
R = (ZZ/333331)[y_0..y_5];
Phi = rationalMap {legacyRationalMap for i to 2 list random(1,R),legacyRationalMap for i to 2 list random(1,R)};
d = degreeSequence Phi;
assert(instance(d,List) and #d == #factor Phi and #d == 2);
assert(all(d,a -> instance(a,Array)));
///

TEST /// -- linearlyNormalEmbedding
X = PP_(ZZ/333331)^(1,4);
f = linearlyNormalEmbedding X;
assert(instance(f,RationalMap) and isIsomorphism f and source f === X);
///

TEST /// -- coneOfLines
K = ZZ/33331;
L = linearSpan {point PP_K^4,point PP_K^4};
p = point L;
assert(dim L == 1 and coneOfLines(L,p) == L);
M = linearSpan {point PP_K^4,point PP_K^4,point PP_K^4};
q = point M;
assert(dim M == 2 and coneOfLines(M,q) == M);
///

TEST /// -- fiberProduct
ringP3 = ZZ/33331[a..d];
C = ideal(c^2-b*d,b*c-a*d,b^2-a*c);
L = ideal(b+c+d,a-d);
phi = first graph legacyRationalMap C;
psi = parametrize L;
F = fiberProduct(phi,psi);
p = projections F;
phi' = check rationalMap({p_0,p_1},projectiveVariety source phi);
psi' = check rationalMap({p_2},projectiveVariety source psi);
assert(phi' * phi == psi' * psi);
///

TEST /// -- schubertCycle and cycleClass
G = GG(ZZ/33331,1,5);
S = schubertCycle({2,1},G);
assert(instance(S,EmbeddedProjectiveVariety) and dim S == dim G - sum {2,1});
S' = schubertCycle({3,0},G);
assert(cycleClass(S + S') == cycleClass S + cycleClass S');
assert(cycleClass schubertCycle({2,1},G,Standard=>true) == cycleClass S);
///

TEST /// -- RAT (hom-sets of rational maps)
K = ZZ/3;
R = ring PP_K^{1,2};
H = Hom(PP_K^{1,2},PP_K^{1,3,2});
assert(class H === RAT);
F = {apply(2,i -> random({1,1},R)),apply(4,i -> random({0,1},R)),apply(3,i -> random({1,0},R))};
f = H F;
assert(instance(f,RationalMap) and f == (Hom(source f,target f)) entries f);
///

TEST /// -- image(WeightedRationalMap,String)
K = ZZ/65521;
X = random({{3},{3}},0_(PP_K(1,1,2,2,3)));
p = point X;
f = (rationalMap p)|X;
Y = image(f,"F4");
assert(dim Y == 2 and degree Y == 4 and degrees Y === {({1}, 2), ({2}, 6)})
assert(image f === Y)
assert(image((rationalMap p)|X) == Y)
///

TEST (/// -- texMath
exampleInput = /// | "///" | ///topLevelMode = WebApp;
K = ZZ/65521;
p := point(PP_K^2,(1,0,0))
C := random(2,p)
p % C
D = random(2,p)
p % D
p ** C
parametrize C
f := super parametrize C
image f;
f
g = parametrize (p ** C)
describe g
describe inverse g
g
inverse g
Hom(C,p)
Hom(C ** p,Dominant)/// | "///" | ///
exampleOutput = /// | "///" | ///
i1 : topLevelMode = WebApp;
i2 : K = ZZ/65521;
i3 : p := point(PP_K^2,(1,0,0))

o3 = $\text{point of coordinates }\left[1,\,0,\,0\right]\text{ in }\mathbb{P}^{2}$

o3 : <samp class="token string">ProjectiveVariety, </samp>$\text{a point}\text{ in }\mathbb{P}^{2}$
i4 : C := random(2,p)

o4 = $\text{irreducible conic curve}\text{ in }\mathbb{P}^{2}$

o4 : <samp class="token string">ProjectiveVariety, </samp>$\text{curve}\text{ in }\mathbb{P}^{2}$
i5 : p % C

o5 = $\text{point of coordinates }\left[1,\,0,\,0\right]\text{ in }\mathbb{P}^{2}$

o5 : <samp class="token string">ProjectiveVariety, </samp>$\text{a point}\text{ in }\mathbb{P}^{2}$<samp class="token string"> (subvariety of codimension </samp>$1$<samp class="token string"> in </samp>$\text{curve}\text{ in }\mathbb{P}^{2}$<samp class="token string">)</samp>
i6 : D = random(2,p)

o6 = $D$

o6 : <samp class="token string">ProjectiveVariety, </samp>$\text{curve}\text{ in }\mathbb{P}^{2}$
i7 : p % D

o7 = $\text{point of coordinates }\left[1,\,0,\,0\right]\text{ in }\mathbb{P}^{2}$

o7 : <samp class="token string">ProjectiveVariety, </samp>$\text{a point}\text{ in }\mathbb{P}^{2}$<samp class="token string"> (subvariety of codimension </samp>$1$<samp class="token string"> in </samp>$D$<samp class="token string">)</samp>
i8 : p ** C

o8 = $\text{curve}\text{ in }\mathbb{P}^{2}\times\mathbb{P}^{2}\text{ cut out by }3\text{ hypersurfaces of multi-degrees }{\left(0,\,2\right)}^{1}\ {\left(1,\,0\right)}^{2}\ $

o8 : <samp class="token string">ProjectiveVariety, </samp>$\text{curve}\text{ in }\mathbb{P}^{2}\times\mathbb{P}^{2}$
i9 : parametrize C

o9 = $\begin{aligned}&amp;\text{rational map between projective varieties}
\\&amp;\text{represented by a tuple of homogeneous polynomials of degree }2
\\&amp;\text{source variety: }\mathbb{P}^{1}
\\&amp;\text{target variety: }\text{irreducible conic curve}\text{ in }\mathbb{P}^{2}
\\&amp;\text{dominance: }\texttt{true}
\\&amp;\text{degree: }1\end{aligned}$

o9 : <samp class="token class-name">RationalMap</samp><samp class="token string"> (</samp>$\text{birational map from }\mathbb{P}^{1}\text{ to }\text{curve}\text{ in }\mathbb{P}^{2}$<samp class="token string">)</samp>
i10 : f := super parametrize C

o10 = $\begin{aligned}&amp;\text{rational map between projective varieties}
\\&amp;\text{represented by a tuple of homogeneous polynomials of degree }2
\\&amp;\text{source variety: }\mathbb{P}^{1}
\\&amp;\text{target variety: }\mathbb{P}^{2}\end{aligned}$

o10 : <samp class="token class-name">RationalMap</samp><samp class="token string"> (</samp>$\text{rational map from }\mathbb{P}^{1}\text{ to }\mathbb{P}^{2}$<samp class="token string">)</samp>
i11 : image f;

o11 : <samp class="token string">ProjectiveVariety, </samp>$\text{curve}\text{ in }\mathbb{P}^{2}$
i12 : f

o12 = $\begin{aligned}&amp;\text{rational map between projective varieties}
\\&amp;\text{represented by a tuple of homogeneous polynomials of degree }2
\\&amp;\text{source variety: }\mathbb{P}^{1}
\\&amp;\text{target variety: }\mathbb{P}^{2}
\\&amp;\text{dominance: }\texttt{false}
\\&amp;\text{image: }\text{irreducible conic curve}\text{ in }\mathbb{P}^{2}\end{aligned}$

o12 : <samp class="token class-name">RationalMap</samp><samp class="token string"> (</samp>$\text{rational map from }\mathbb{P}^{1}\text{ to }\mathbb{P}^{2}$<samp class="token string">)</samp>
i13 : g = parametrize (p ** C)

o13 = $g$

o13 : <samp class="token class-name">RationalMap</samp><samp class="token string"> (</samp>$\text{rational map from }\mathbb{P}^{1}\text{ to }\text{curve}\text{ in }\mathbb{P}^{2}\times\mathbb{P}^{2}$<samp class="token string">)</samp>
i14 : describe g

o14 = $\begin{aligned}&amp;\text{rational map between projective varieties}
\\&amp;\text{represented by }2\text{ tuples of homogeneous polynomials of degrees }\left(0,\,2\right)
\\&amp;\text{source variety: }\mathbb{P}^{1}
\\&amp;\text{target variety: }\text{rational curve}\text{ in }\mathbb{P}^{2}\times\mathbb{P}^{2}\text{ cut out by }3\text{ hypersurfaces of multi-degrees }{\left(0,\,2\right)}^{1}\ {\left(1,\,0\right)}^{2}\ 
\\&amp;\text{base locus: }\emptyset \subseteq \mathbb{P}^{1}
\\&amp;\text{dominance: }\texttt{true}
\\&amp;\text{multidegree: }\left\{1,\:2\right\}
\\&amp;\text{degree: }1
\\&amp;\text{degree sequence (map 1/2): }\left[0\right]
\\&amp;\text{degree sequence (map 2/2): }\left[2\right]
\\&amp;\text{coefficient ring: }K\end{aligned}$
i15 : describe inverse g

o15 = $\begin{aligned}&amp;\text{rational map between projective varieties}
\\&amp;\text{represented by a tuple of homogeneous polynomials of degree }\left(0,\,1\right)
\\&amp;\text{source variety: }\text{rational curve}\text{ in }\mathbb{P}^{2}\times\mathbb{P}^{2}\text{ cut out by }3\text{ hypersurfaces of multi-degrees }{\left(0,\,2\right)}^{1}\ {\left(1,\,0\right)}^{2}\ 
\\&amp;\text{target variety: }\mathbb{P}^{1}
\\&amp;\text{base locus: }\emptyset \subseteq \mathbb{P}^{2}\times\mathbb{P}^{2}
\\&amp;\text{dominance: }\texttt{true}
\\&amp;\text{multidegree: }\left\{2,\:1\right\}
\\&amp;\text{degree: }1
\\&amp;\text{degree sequence (map 1/1): }\left[\left(0,\,1\right),\,\left(0,\,1\right)\right]
\\&amp;\text{coefficient ring: }K\end{aligned}$
i16 : g

o16 = $g$

o16 : <samp class="token class-name">RationalMap</samp><samp class="token string"> (</samp>$\text{isomorphism from }\mathbb{P}^{1}\text{ to }\text{curve}\text{ in }\mathbb{P}^{2}\times\mathbb{P}^{2}$<samp class="token string">)</samp>
i17 : inverse g

o17 = $\begin{aligned}&amp;\text{rational map between projective varieties}
\\&amp;\text{represented by a tuple of homogeneous polynomials of degree }\left(0,\,1\right)
\\&amp;\text{source variety: }\text{rational curve}\text{ in }\mathbb{P}^{2}\times\mathbb{P}^{2}\text{ cut out by }3\text{ hypersurfaces of multi-degrees }{\left(0,\,2\right)}^{1}\ {\left(1,\,0\right)}^{2}\ 
\\&amp;\text{target variety: }\mathbb{P}^{1}
\\&amp;\text{base locus: }\emptyset \subseteq \mathbb{P}^{2}\times\mathbb{P}^{2}
\\&amp;\text{dominance: }\texttt{true}
\\&amp;\text{multidegree: }\left\{2,\:1\right\}
\\&amp;\text{degree: }1\end{aligned}$

o17 : <samp class="token class-name">RationalMap</samp><samp class="token string"> (</samp>$\text{isomorphism from }\text{curve}\text{ in }\mathbb{P}^{2}\times\mathbb{P}^{2}\text{ to }\mathbb{P}^{1}$<samp class="token string">)</samp>
i18 : Hom(C,p)

o18 = $\begin{aligned}&amp;\text{Hom-set of rational maps}
\\&amp;\text{from }\text{irreducible conic curve}\text{ in }\mathbb{P}^{2}
\\&amp;\text{to }\text{point of coordinates }\left[1,\,0,\,0\right]\text{ in }\mathbb{P}^{2}\end{aligned}$

o18 : $\operatorname{Hom}\left(\text{curve}\text{ in }\mathbb{P}^{2},\text{a point}\text{ in }\mathbb{P}^{2}\right)$
i19 : Hom(C ** p,Dominant)

o19 = $\begin{aligned}&amp;\text{Class of dominant rational maps}
\\&amp;\text{from }\text{curve}\text{ in }\mathbb{P}^{2}\times\mathbb{P}^{2}\text{ cut out by }3\text{ hypersurfaces of multi-degrees }{\left(0,\,1\right)}^{2}\ {\left(2,\,0\right)}^{1}\ 
\\&amp;\text{to }\text{any variety}\end{aligned}$

o19 : $\operatorname{Hom}\left(\text{curve}\text{ in }\mathbb{P}^{2}\times\mathbb{P}^{2},\ast,\mathrm{Dominant}\right)$
i20 : 
/// | "///" | ///
stripWebAppTags = s -> replace(concatenate("[",apply((17,18,19,20,28,29,30,14,21),ascii),"]"),"",s);
(err,out) = capture exampleInput;
assert not err
assert(stripWebAppTags out === exampleOutput)
///)

TEST /// -- 21 Nov 2026: fixed a bug in isWellDefined for targets with multiple factors
K = ZZ/101;
(t0,t1) = toSequence gens ring PP_K^1;
(x0,x1,y0,y1) = toSequence gens ring PP_K^{1,1};
D = projectiveVariety ideal(x0*y1-x1*y0);
H = Hom(PP_K^1,D);
Phi = H {{t0,t1},{t1,t0}};
assert(not isWellDefined Phi)
Phi' = super Phi;
assert isWellDefined Phi';
Phi' = rationalMap(Phi',projectiveVariety ideal(x0*y0-x1*y1));
assert isWellDefined Phi';
assert(image Phi' === target Phi')
///

TEST /// -- rationalMap returns objects of the class RationalMap
K = ZZ/33331; R = K[x_0..x_3];
F = {x_2^2-x_1*x_3,x_1*x_2-x_0*x_3,x_1^2-x_0*x_2};
f = legacyRationalMap F;
Phi = rationalMap f;
assert(instance(Phi,RationalMap) and Phi === rationalMap f and Phi == f)
Phi' = rationalMap F;
assert(instance(Phi',RationalMap) and Phi' == Phi)
Psi = rationalMap(F,Dominant=>true);
assert(instance(Psi,RationalMap) and target Psi == image Phi)
assert(instance(rationalMap(f,Dominant=>true),RationalMap))
g = segre(K[y_0,y_1,z_0,z_1,Degrees=>{2:{1,0},2:{0,1}}]);
assert(instance(rationalMap g,RationalMap) and rationalMap g === rationalMap g)
X = projectiveVariety ideal F;
assert(rationalMap X <==> rationalMap {legacyRationalMap ideal X})
assert(rationalMap(X,X) == 1_X)
assert(toString class Phi == "RationalMap")
///

TEST /// -- 2 Dec 2026: ===> for (cones over) Segre products PP^a x PP^b
X = image segreEmbedding PP_(ZZ/65521)^{2,2}
f = X ===> X;
assert(f == 1)
Y = random X;
assert(dim Y == 4 and X != Y)
g = X ===> Y;
assert(g X === Y and g^* Y === X)
cX = cone X;
CX = source cX;
assert(dim CX == 5 and codim CX == 4 and degrees CX == {({2},9)} and target cX === X);
cY = cone Y;
CY = source cY;
assert(dim CY == 5 and codim CY == 4 and degrees CY == {({2},9)} and target cY === Y)
h = CX ===> CY;
assert(h CX === CY and h^* CY === CX)
(vCX,vCY) = (baseLocus cX,baseLocus cY);
assert(dim vCX == 0 and isSubset(vCX,CX) and dim vCY == 0 and isSubset(vCY,CY))
assert(h vCX == vCY and h^* vCY == vCX)
Z = image segreEmbedding PP_(ZZ/65521)^{1,2};
W = random Z;
k = Z ===> W;
assert(k Z === W and k^* W === Z)
///

TEST /// -- 2 Dec 2026: the ambient space is a unique object; forceImage with a variety equal to the target; TeX of describe
K = ZZ/65521; P = PP_K^3; R = ring P; t = gens R;
S = random(3,0_P); p = point P;
J = p ++ S;
assert(J === P and ambient J === P and S + P === P and P * P === P and P \ S === P and projectiveVariety ideal 0_R === P)
assert(tangentSpace(projectiveVariety ideal(t_1*t_2-t_3^2),point(P,{1,0,0,0})) === P)
assert(J * p == p and J + p === P and rationalMap(J,P) == 1)
f = rationalMap point P;
assert(f S === target f and f^* target f === P)
forceImage(f,image(f,1));
assert(image f === target f)
g = rationalMap point P;
V = g @@ 1;
forceImage(V,g S);
assert(image V === target g)
Q = random(2,0_(PP_K^4));
h = rationalMap(clean super parametrize Q,Q);
Y = image(h,2);
assert(Y == Q and Y =!= Q)
forceImage(h,Y);
assert(image h === Q and h#"isDominant" === true)
C = random(2,0_(PP_K^2));
C' = projectiveVariety ideal((gens ideal C)_(0,0));
assert(C' == C and C' =!= C)
i = rationalMap(C,C');
assert(i == 1 and i^0 == 1_C)
Z = random(2,0_P);
Z.cache#"customNetTexDescription" = ("first line" || "second line","\\begin{aligned}&\\text{first line}\\\\&\\text{second line}\\end{aligned}");
d = texMath describe rationalMap(Z,P);
assert(#select("\\\\begin\\{aligned\\}",d) == 2 and #select("\\\\end\\{aligned\\}",d) == 2)
///

TEST /// -- 27 Dec 2026: degree and multidegree of an empty variety given by a non-saturated ideal
P = PP_(ZZ/101)^2;
p = point P;
f = rationalMap(p,1);
W = f p;
assert(dim W == -1 and degree W == 0 and multidegree W == 0)
assert(degree projectiveVariety(ideal vars ring P,Saturate=>false) == 0)
///
