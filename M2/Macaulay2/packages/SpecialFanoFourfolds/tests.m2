
------------------------------------------------------------------------
------------------------------- Tests ----------------------------------
------------------------------------------------------------------------

TEST /// -- Test 0 -- cubic fourfolds from strings: describe, discriminant, parameterCount
strIn := {"quintic del Pezzo surface", "quartic scroll", "3-nodal septic scroll", "one-nodal septic del Pezzo surface", "general cubic 4-fold of discriminant 38", "general cubic 4-fold of discriminant 42", "cubic 4-fold of discriminant 48"};
strOut := "Special cubic fourfold of discriminant 14
containing a rational surface of degree 5 and sectional genus 1
cut out by 5 hypersurfaces of degree 2
Special cubic fourfold of discriminant 14
containing a rational surface of degree 4 and sectional genus 0
cut out by 6 hypersurfaces of degree 2
Special cubic fourfold of discriminant 26
containing a 3-nodal surface of degree 7 and sectional genus 0
cut out by 13 hypersurfaces of degree 3
Special cubic fourfold of discriminant 26
containing a 1-nodal surface of degree 7 and sectional genus 1
cut out by 14 hypersurfaces of degree 3
Special cubic fourfold of discriminant 38
containing a rational surface of degree 10 and sectional genus 6
cut out by 10 hypersurfaces of degree 3
Special cubic fourfold of discriminant 42
containing a 5-nodal surface of degree 9 and sectional genus 2
cut out by 9 hypersurfaces of degree 3
Special cubic fourfold of discriminant 48
containing a 6-nodal surface of degree 9 and sectional genus 2
cut out by 5 hypersurfaces of degrees 2^1 3^4 
";
X = apply(strIn,cubicFourfold);
-- X = apply(strIn,x -> cubicFourfold(x,InputCheck=>10,Verbose=>true));
assert all(X,x -> x.cache#?(surface x,"label"));
assert(concatenate apply(X,x -> toString net describe x | newline) == strOut);
Y = apply(X,x -> cubicFourfold surface x);
assert all(Y,y -> not y.cache#?(surface y,"label"));
assert(apply(Y,discriminant) == {14,14,26,26,38,42,48});
assert(concatenate apply(Y,y -> toString net describe y | newline) == strOut);
assert(parameterCount(Y_0,Verbose=>true) == (1, (25, 35, 5)) and parameterCount(Y_1,Verbose=>true) == (1, (28, 29, 2)));
///

TEST /// -- Test 1 (1/2) -- GM fourfolds from strings: describe, discriminant, parameterCount, toGrass
strIn := {"sigma-plane", "rho-plane", "tau-quadric"};
strOut := "Special Gushel-Mukai fourfold of discriminant 10('')
containing a plane
whose class in G(1,4) is s_(3,1)
Type: ordinary   {ID: 4}
Special Gushel-Mukai fourfold of discriminant 12
containing a plane
whose class in G(1,4) is s_(2,2)
Type: ordinary   {ID: 8}
Special Gushel-Mukai fourfold of discriminant 10(')
containing a surface of degree 2 and sectional genus 0
cut out by 6 hypersurfaces of degrees 1^5 2^1 
whose class in G(1,4) is s_(3,1)+s_(2,2)
Type: ordinary
";
X = apply(strIn,gushelMukaiFourfold);
assert(apply(X,x -> x.cache#(surface x,"label")) == {"GM-V1-4", "GM-V1-8", "tau-quadric"});
assert(concatenate apply(X,x -> toString describe x | newline) == strOut);
Y = apply(X,x -> gushelMukaiFourfold(sub(ideal (toGrass x) surface x,ring target toGrass x),InputCheck=>0))
assert all(Y,y -> not y.cache#?(surface y,"label"));
assert(apply(Y,discriminant) == {10, 12, 10});
assert(concatenate apply(Y,y -> toString describe y | newline) == strOut);
assert(parameterCount(Y_0,Verbose=>true) == (2, (34, 4, 0)) and parameterCount(Y_1,Verbose=>true) == (3, (34, 3, 0)));
///

TEST /// -- Test 2 (2/2) -- GM fourfolds from strings: describe, discriminant, parameterCount, toGrass
strIn := {"cubic scroll", "quintic del Pezzo surface", "general GM 4-fold of discriminant 20"};
strOut := "Special Gushel-Mukai fourfold of discriminant 12
containing a surface of degree 3 and sectional genus 0
cut out by 7 hypersurfaces of degrees 1^4 2^3 
whose class in G(1,4) is 2*s_(3,1)+s_(2,2)
Type: ordinary   {ID: 5}
Special Gushel-Mukai fourfold of discriminant 10('')
containing a surface of degree 5 and sectional genus 1
cut out by 8 hypersurfaces of degrees 1^3 2^5 
whose class in G(1,4) is 3*s_(3,1)+2*s_(2,2)
Type: ordinary   {ID: 2}
Special Gushel-Mukai fourfold of discriminant 20
containing a surface of degree 9 and sectional genus 2
cut out by 19 hypersurfaces of degree 2
whose class in G(1,4) is 6*s_(3,1)+3*s_(2,2)
Type: ordinary   {ID: 24}
";
X = apply(strIn,x -> clean gushelMukaiFourfold x);
debug SpecialFanoFourfolds;
assert(apply(X,recognize) == {"GM-V1-5", "GM-V1-2", "GM-V1-24"});
assert(concatenate apply(X,x -> toString describe x | newline) == strOut);
Y = apply(X,x -> gushelMukaiFourfold(sub(ideal (toGrass x) surface x,ring target toGrass x),InputCheck=>0))
assert all(Y,y -> not y.cache#?(surface y,"label"));
assert(apply(Y,discriminant) == {12, 10, 20});
assert(concatenate apply(Y,y -> toString describe y | newline) == strOut);
assert(parameterCount(Y_1,Verbose=>true) == (1, (24, 18, 3)));
///

TEST /// -- Test 3 -- 21 examples from GMtables
X = for i from 1 to 21 list (
   A = GMtables(i,ZZ/65521);
   time gushelMukaiFourfold((legacyRationalMap(ideal A_0,Dominant=>2)) ideal A_1,InputCheck=>0)
);
S = apply(X,x -> surface x);
assert(apply(X,x -> degree surface x) === {2, 4, 14, 5, 9, 1, 3, 7, 1, 10, 10, 14, 12, 8, 9, 11, 9, 7, 10, 4, 12});
assert(apply(X,x-> sectionalGenus surface x) == {0, 0, 8, 1, 3, 0, 0, 2, 0, 4, 3, 8, 5, 2, 3, 5, 2, 0, 3, 0, 5});
assert(last cycleClass X_18 == (6,4) and discriminant X_18 == 24);
assert(last cycleClass X_7 == (4,3) and discriminant X_7 == 12);
///

TEST /// -- Test 4 -- parametrizations of Fano fourfolds
setRandomSeed 0;
for dg in {(2,0),(3,1),(4,1),(5,1),(4,3),(6,4),(8,5),(10,6),(12,7),(14,8),(16,9),(18,10)} do (
    <<"(d,g) = "<<dg<<endl;
    X = fanoFourfold dg;
    assert(dim X == 4 and degree X == dg_0 and (genera ideal X)_3 == dg_1);
    if member(dg,{(2,0),(4,1),(5,1),(16,9)}) then (
        time f = parametrizeFanoFourfold X;
        assert(source f == ambient source f and dim source f == 4);
        assert(target f === X);
        g = f#"inverse";
        assert(g =!= null);
        p = point source f;
        assert(g f p == p);
    );
);
///

TEST /// -- Test 5 -- rational and unirational parametrizations
X = cubicFourfold surface({3,4},ZZ/333331);
time h = parametrize X;
assert(degree(h,Strategy=>"random point") == 1 and target h === X and ambient source h == source h and h#"inverse" =!= null);
time f = unirationalParametrization X;
assert(# factor f == 1 and target f === X and unique degrees ideal matrix first factor f == {{10}});
assert isSubset(f point source f,X);
S = schubertCycle({3,1},GG(ZZ/33331,1,4),Standard=>true);
Y = gushelMukaiFourfold S;
time g = parametrize Y;
assert(degree(g,Strategy=>"random point") == 1 and target g === Y and dim ambient source g == 5 and dim source g == 4 and g#"inverse" =!= null);
time g = unirationalParametrization Y;
assert(# factor g == 1 and target g === Y and unique degrees ideal matrix first factor g == {{14}})
assert isSubset(g point source g,Y)
///

TEST /// -- Test 6 (1/3) -- associated K3 surfaces
f = last building associatedK3surface(cubicFourfold "quartic scroll",Verbose=>false);
assert(f#"image" =!= null and dim image f == 2 and degree image f == 14 and dim target f == 8)
///

TEST /// -- Test 7 (2/3) -- associated K3 surfaces
g = last building associatedK3surface(cubicFourfold "quintic del Pezzo surface",Verbose=>true,Singular=>false);
assert(g#"image" =!= null and dim image g == 2 and degree image g == 14 and dim target g == 8)
///

TEST /// -- Test 8 (3/3) -- associated K3 surfaces
building associatedK3surface(gushelMukaiFourfold "tau-quadric",Verbose=>false);
///

TEST /// -- Test 9 -- simple tests on schubertCycle
debug MultiprojectiveVarieties;
S = schubertCycle({2,2},GG(ZZ/33331,1,4),Standard=>true)
assert(idealOfSubvariety S == idealOfSubvariety tangentialChowForm(projectiveVariety ideal((Grass(0,4,ZZ/33331,Variable=>"x"))_0,(Grass(0,4,ZZ/33331,Variable=>"x"))_1),1,1))
S = schubertCycle({3,2,1},GG(ZZ/33331,2,5),Standard=>true)
use ring ambientVariety S;
assert(idealOfSubvariety S == ideal(x_(0,4,5),x_(0,3,5),x_(1,2,5),x_(0,2,5),x_(0,1,5),x_(2,3,4),x_(1,3,4),x_(0,3,4),x_(1,2,4),x_(0,2,4),x_(0,1,4),x_(1,2,3),x_(0,2,3),x_(0,1,3),x_(0,1,2)))
///

TEST /// -- Test 10 (1/2) -- detectCongruence
X = cubicFourfold("quintic del Pezzo surface",ZZ/33331);
detectCongruence(X,Verbose=>true);
///

TEST /// -- Test 11 (2/2) -- detectCongruence
use Grass(1,4,ZZ/33331);
S31 = ideal(p_(3,4),p_(2,4),p_(1,4),p_(0,4),p_(2,3),p_(1,3),p_(1,2));
Y = gushelMukaiFourfold(S31,InputCheck=>0);
assert(not Y.cache#?(surface Y,"label")); Y.cache#(surface Y,"label") = "GM-V1-4";
detectCongruence(Y,Verbose=>true);
-- Y = gushelMukaiFourfold("18",ZZ/3331);
-- detectCongruence Y;
///

TEST /// -- Test 12 (1/2) -- GM fourfolds containing nodal surfaces
debug SpecialFanoFourfolds;
K = ZZ/65521;
X = makeGMfromCurveOnSurfaceInP6((surface({2,0,0,0},K,ambient=>6)).cache#"takeCurve" (1,(0,0,0)),InputCheck=>0);
assert(discriminant X == 36);
assert(numberNodes surface X == 1);
X' = random X;
assert(surface X === surface X' and ambientFivefold X === ambientFivefold X' and isSubset(surface X',X') and dim(X*X') == 3);
assert(discriminant X' == 44 and discriminant X == 44);
///

TEST /// -- Test 13 (2/2) -- GM fourfolds containing nodal surfaces
X = gushelMukaiFourfold("nodal surface of degree 11 and genus 3 with class (7,4)",ZZ/33331,InputCheck=>0);
assert(discriminant X == 26 and last cycleClass X == (7,4) and degree surface X == 11 and sectionalGenus surface X == 3);
Y = gushelMukaiFourfold("nodal D44",ZZ/33331,InputCheck=>0);
assert(discriminant Y == 44 and last cycleClass Y == (6,3) and degree surface Y == 9 and sectionalGenus surface Y == 1);
///

TEST /// -- Test 14 -- gluing scrolls along curves
debug SpecialFanoFourfolds
S = surface({3,4,0,0},ambient=>6);
for a in {((1,0),(1,{2,0,0})),((2,0),(1,{1,0,0})),((3,0),(1,{0,0,0})),((4,0),(2,{2,0,0})),((5,0),(2,{1,0,0})),((5,1),(3,{4,0,0}))} do (
    (d,g) := first a;
    C := S.cache#"takeCurve" last a;
    assert(degree C == d and sectionalGenus C == g);
    B := glueScroll C;
    assert(dim B == 3 and degree B == 3 and degrees B == {({1},1),({2},3)} and isSubset(C,S*B));
    if g == 0 then (
        B' := glueScroll' C;
        assert(dim B' == 4 and degree B' == 4 and degrees B' == {({2},1),({3},3)} and isSubset(C,B'*S));
    );
);
C = (surface({3,3,0,0},ZZ/333331)).cache#"takeCurve" (2,{0,0,0});
assert(dim C == 1 and degree C == 6 and sectionalGenus C == 0)
B = glueScroll' C;
assert(dim B == 4 and degree B == 4 and degrees B == {({2},1), ({3},3)} and isSubset(C,B) and isSubset(C,(ambientVariety C)*B))
///

TEST /// -- Test 15 -- Gushel-Mukai fourfolds of given ID constructed from scratch
debug SpecialFanoFourfolds;
K = ZZ/33331;
X = specialFourfold("GM-5",K);
assert(instance(X,GushelMukaiFourfold) and fourfoldID X == 5)
Y = gushelMukaiFourfold("GM-34",K);
assert(fourfoldID Y == 34 and (surface Y).cache#"linear system on PP^2" == {3,1})
S = surface({8,0,8,2},GG(K,1,4),(9,5));
assert(degree S == 14 and sectionalGenus S == 7 and toString cycleClass S == "9*s_(3,1)+5*s_(2,2)")
assert(try (gushelMukaiFourfold("GM-40",K); false) else true)
///

TEST /// -- Test 16 -- new description for fourfolds in v.2.8
X = cubicFourfold "quartic scroll";
mirrorFourfold X;
s1 = "Special cubic fourfold of discriminant 14
containing a rational surface of degree 4 and sectional genus 0
cut out by 6 hypersurfaces of degree 2
K3 status: [▓▓▓░░ / ▓▓▓▓▓]
Mirror fourfold: quadric hypersurface in PP^5
Surface U: surface of degree 10 and sectional genus 7 cut out by 7 hypersurfaces of degrees 2^1 3^6, χ(O_U) = 2";
assert(toString describe X === s1)
associatedK3surface X
s2 = "Special cubic fourfold of discriminant 14
containing a rational surface of degree 4 and sectional genus 0
cut out by 6 hypersurfaces of degree 2
K3 status: [▓▓▓▓▓ / ▓▓▓▓▓]
Mirror fourfold: quadric hypersurface in PP^5
Surface U: surface of degree 10 and sectional genus 7 cut out by 7 hypersurfaces of degrees 2^1 3^6, χ(O_U) = 2
Exceptional curves: an irreducible conic curve
Minimal K3 surface Ũ: surface in PP^8 of degree 14 and sectional genus 8 cut out by 15 hypersurfaces of degree 2";
assert(toString describe X === s2)
///

TEST /// -- Test 17
X = specialFourfold "plane in PP^7";
assert(discriminant X == 31);
S = associatedHorikawaSurface X;
assert((dim S,dim ambient S,degree S,sectionalGenus S,degrees S) == (2, 4, 9, 9, {({3}, 1), ({4}, 3)}))
///

TEST /// -- Test 18 -- curves on surfaces from plane linear systems: takeCurve, internal projections, weighted pullbacks
debug MultiprojectiveVarieties;
K := ZZ/65521;
S = surface({3,4},K);
assert(dim S == 2 and dim ambient S == 5 and degree S == 5 and sectionalGenus S == 1)
L = S.cache#"takeCurve"(1,{2});
Q = S.cache#"takeCurve"(2,{4});
C = S.cache#"takeCurve"(3,{0});
assert(all({L,Q,C},Z -> dim Z == 1 and isSubset(Z,S)))
assert((degree L,sectionalGenus L) == (1,0) and (degree Q,sectionalGenus Q) == (2,0) and (degree C,sectionalGenus C) == (9,1))
assert(Q.cache#?"rationalParametrization" and not C.cache#?"rationalParametrization")
D = internalProjection_2 C;
assert(dim ambient D == 3 and degree D == 7 and sectionalGenus D == 1)
P := PP_K(1,1,1,4);
x := gens ring P;
f := (rationalMap {{x_0^4,x_0^3*x_1,x_0^3*x_2,x_3}}) << (ambient D);
E = f^* D;
assert(dim E == 1 and f E == D)
///

TEST /// -- test 19 DSCF
-- generateInputsForRunExampleTest 6
debug SpecialFanoFourfolds;
runExampleTest(6,64997,4,0,20,6,4,2,4,1,0,0,0,4,matrix {{6, 5}, {5, -2}})
///

TEST /// -- test 20 DSCF
debug SpecialFanoFourfolds;
(B,V,C) = GMtables(1,ZZ/65521);
assert(B * V == C and dim C == 1)
X = specialFourfold(B & V);
t = genRingIntMatr3x3()
assert(latticeIntersectionMatrix3x3 X == matrix {{3, 3, 2}, {3, 7, t}, {2, t, 4}})
///

TEST /// -- test 21 DSCF
debug SpecialFanoFourfolds;
debug MultiprojectiveVarieties;
S = nodalProjection surface {3,3};
n = inverseNormalizationMapRaw(S,"S",1,true);
assert(dim target n == 6 and dim image n == 2 and degree image n == 6 and euler hilbertPolynomial image n == 1)
S' = nodalProjection surface {3,1};
n' = inverseNormalizationMapExperimentalRaw(S',"S'",1,true)
assert(dim target n' == 8 and dim image n' == 2 and degree image n' == 8 and euler hilbertPolynomial image n' == 1)
///

TEST /// -- test 22 DSCF
debug SpecialFanoFourfolds;
L = discoverCubicFourfoldsInC8({4,4,3,2,1},1,4,5,7,"test_file",true,300,{});
assert(apply(L,discriminant) == {14, 20, 24, 32, 38})
assert(apply(L, X -> det latticeIntersectionMatrix3x3 X) == {29, 37, 37, 45, 45})
assert(fileExists "test_file.txt" and fileExists "test_file_commands.m2")
removeFile "test_file.txt"
removeFile "test_file_commands.m2"
///

TEST /// -- test 23 DSCF -- switch between Fano map types
debug SpecialFanoFourfolds;
X = specialFourfold("DSCF-"|(toString 6))
E = polarizedK3surface(X,Verbose=>true,Strategy=>("Approximate","MapFromU-Virtual"),FanoMapType=>"P2xP2")
assert(computationStatus X == 2);
(mu,U,LC,f) = building E;
assert(U === surface mirrorFourfold X);
assert(mirrorFourfold mirrorFourfold X === X);
assert(degree U == 19 and sectionalGenus U == 15 and euler hilbertPolynomial U == 4);
W = target mu;
assert(W == mirrorFourfold X);
assert isDeformationP2P2 mirrorFourfold X
assert(isFanoMapToP2xP2 X and fanoRationalMap X === mu);
assert(E#"LatticePolarization" === null);
polarizedK3surface(X,Verbose=>true);
assert(E#"LatticePolarization" =!= null);
assert(computationStatus X == 2);
assert(isVirtualLatticeK3 E);
assert instance(latticePolarization E, LatticePolarizationOnK3Surface);
assert(latticeMatrix latticePolarization E == matrix {{3, 7}, {7, 2}});
assert(recoverFourfold E === X and recoverFourfold projectiveVariety E === X);
assert("Approximate" === U.cache#"strategy for surface U");
assert(not U.cache#?"birational maps from X to W and from W to X");
E' = polarizedK3surface(X,Verbose=>true,Strategy=>("Inverse","MapFromW-Virtual"),FanoMapType=>"Standard")
W' = mirrorFourfold X;
U' = (building E')_1;
assert(not isDeformationP2P2 W');
assert(isFanoMapStandard X and fanoRationalMap X === first building E');
assert(E'#"LatticePolarization" === null);
polarizedK3surface(X,Verbose=>true);
assert(E'#"LatticePolarization" =!= null);
assert(computationStatus X == 3);
assert(isVirtualLatticeK3 E');
assert instance(latticePolarization E', LatticePolarizationOnK3Surface);
assert(latticeMatrix latticePolarization E' ==  matrix {{6, 12}, {12, 2}});
assert(recoverFourfold E' === X and recoverFourfold projectiveVariety E' === X);
assert("Inverse" === U'.cache#"strategy for surface U");
assert(U'.cache#?"birational maps from X to W and from W to X");
E'' = polarizedK3surface polarizedK3surface(X,Verbose=>true,Strategy=>"Approximate",FanoMapType=>"P2xP2")
assert(isDeformationP2P2 mirrorFourfold X);
assert(latticeMatrix latticePolarization E'' == matrix {{3, 7}, {7, 2}});
///

TEST /// -- test 24 DSCF
-- reduced complexity to avoid memory allocation failures
debug SpecialFanoFourfolds;
for i in {1,5,7,20,40} do assert(recognize specialFourfold("DSCF-"|(toString i)) === "DSCF-V1-"|toString(i))
///

TEST /// -- test 25 DSCF -- Tregub
debug SpecialFanoFourfolds;
K = ZZ/65521;
S = PP_K^(2,2);
P = linearSpan {point S,point S,point S};
X = specialFourfold(S & P);
describe X
assert(latticeIntersectionMatrix3x3 X == matrix {{3, 4, 1}, {4, 12, 3}, {1, 3, 3}})
Utilde = polarizedK3surface(X,Strategy=>"Approximate",Verbose=>true)
assert(X.cache#(first surfaces X,last surfaces X,"labelDSCF") === "Tregub1")
assert(recognize X === "Tregub1")
(mu,U,C,f) = building Utilde;
assert(degree U == 18 and sectionalGenus U == 10 and euler hilbertPolynomial U == -1)
///

TEST /// -- test 26 DSCF
-- generateInputsForRunExampleTest 33
debug SpecialFanoFourfolds;
runExampleTest(33,42169,8,1,56,13,8,2,7,7,3,1,0,8,matrix {{14, 9}, {9, 2}})
///

TEST /// -- test 27 DSCF
-- generateInputsForRunExampleTest 21
debug SpecialFanoFourfolds;
runExampleTest(21,38113,7,1,38,16,10,2,8,8,3,2,0,10,matrix {{18, 9}, {9, 2}})
///

TEST /// -- test 28 DSCF
debug SpecialFanoFourfolds;
X = specialFourfold surface((2,0,0),(1,0,0),ZZ/61001);
assert(char coefficientRing X === 61001);
T = polarizedK3surface polarizedK3surface X;
assert(computationStatus T == 4)
f = map(T,1,1);
assert(source f === projectiveVariety T and dim ambient source f == 4 and dim ambient target f == 8)
E = image f;
assert(dim E == 2 and degree E == 14 and sectionalGenus E == 8)
T' = polarizedK3surface(T,Strategy=>"MapFromU-Virtual")
assert(computationStatus T == 3)
assert instance(T'(1,1),LatticePolarizationOnK3Surface)
Y = toExternalString X;
assert(#Y > 10000)
Y = value Y;
assert(recognize Y === "DSCF-V1-6")
assert(sanityCheckDSCF polarizedK3surface Y)
///

TEST /// -- test 29 isAdmissible
-- The admissible discriminants of special cubic fourfolds in [0,150]
-- match the known list (cf. Hassett's classification): 14, 26, 38, 42, 62,
-- 74, 78, 86, 98, 114, 122, 134, 146.
assert(select(150, isAdmissible) == {14, 26, 38, 42, 62, 74, 78, 86, 98, 114, 122, 134, 146});
assert(isAdmissible 14);
assert(not isAdmissible 6);    -- d must exceed 6
assert(not isAdmissible 7);    -- d must be even
assert(not isAdmissible 8);    -- d % 4 must be nonzero
assert(not isAdmissible 18);   -- d % 9 must be nonzero
///

TEST /// -- test 30 isAdmissibleGM
-- The admissible discriminants of Gushel-Mukai fourfolds in [0,150]
-- match the known list.
assert(select(150, isAdmissibleGM) == {10, 20, 26, 34, 50, 52, 58, 68, 74, 82, 100, 106, 116, 122, 130, 146, 148});
assert(isAdmissibleGM 10);
assert(isAdmissibleGM 20);
assert(not isAdmissibleGM 8);   -- d must exceed 8
assert(not isAdmissibleGM 12);  -- a small prime in d with the wrong residue mod 4
assert(not isAdmissibleGM 16);  -- d % 8 must not be 0
///

TEST /// -- test 31 -- K3 surface of genus 2
X = specialFourfold surface((2,0),(1,0));
E = polarizedK3surface polarizedK3surface(X,Strategy=>"Genus2Curve")
assert(genus E == 4 and degree E == 6 and degree surface E == 6)
E' = E(1,0,Verbose=>true)
assert(genus E' == 4 and degree E' == 6 and degree surface E' == 6)
E'' = E'(0,1)
assert(genus E'' == 2 and degree E'' == 2 and degree surface E'' == 6 and degrees ring ambient surface E'' === {{1},{1},{1},{3}})
f = last building E'';
(f1,f2,f3) = toSequence f.cache#"CompositionFactors";
vf = value f;
assert(vf == f1 * f2 * f3)
assert(source f === (building E)_1 and target f === surface E'')
(p,q) := (point source f,point target f)
assert(p == f^* f p and q == f f^* q)
assert(p == vf^* vf p and q == vf vf^* q)
assert(E'(2,Verbose=>false) === E'')
L'' = latticePolarization E''
h = map(L'',1,1)
assert(instance(h,WeightedRationalMap) and dim target h == 12)
g = quadricFibration map(L'',1,0);
assert(dim target g == 2 and dim discriminant g == 1 and degree discriminant g == 6 and dim singularLocus discriminant g == -1)
///

TEST /// -- test 32 -- texTable
debug SpecialFanoFourfolds;
checkTexTable = F -> (
    if findProgram("pdflatex",RaiseError=>false) === null then return;
    texTableRaw(F,OpenPDF=>false);
    assert fileExists "tableK3.pdf";
    removeFile "tableK3.pdf";
    texTableRaw(F,"IncludeK3Info"=>false,OpenPDF=>false);
    assert fileExists "tableAll.pdf";
    removeFile "tableAll.pdf";
    if instance(F_0,IntersectionOfThreeQuadricsInP7) then associatedHorikawaSurface F_0 else associatedK3surface F_0;
    if instance(F_0,DoublySpecialCubicFourfold) then polarizedK3surface F_0;
    apply(F,parameterCount);
    texTableRaw(F,OpenPDF=>false);
    assert fileExists "tableK3.pdf";
    removeFile "tableK3.pdf";
    texTableRaw(F,"IncludeK3Info"=>false,OpenPDF=>false);
    assert fileExists "tableAll.pdf";
    removeFile "tableAll.pdf";
);
checkTexTable {cubicFourfold "quartic scroll", cubicFourfold(PP_(ZZ/65521)^(2,2))};
checkTexTable {specialFourfold "plane in PP^7"};
X = specialFourfold surface((2,0,0),(1,0,0));
checkTexTable {X,X}
///

TEST /// -- test 33 -- restrictions to fourfolds sharing the same underlying fourfold; normalSheafVanishingAlong
K = ZZ/65521; P = PP_K^5;
S = linearSpan {point P, point P, point P}; T = linearSpan {point P, point P, point P};
X = random(3,S+T);
X1 = specialFourfold(S,X,InputCheck=>0); X2 = specialFourfold(T,X,InputCheck=>0);
Z = specialFourfold(S & T,X,InputCheck=>0); Z' = specialFourfold(T & S,X,InputCheck=>0);
assert(X1.cache === X2.cache and Z.cache === X.cache and Z'.cache === X.cache)
f = rationalMap point P;
L = {f|X,f|X1,f|X2,f|Z,f|Z'};
assert(apply(L,source) === {X,X1,X2,Z,Z'} and {f|X,f|X1,f|X2,f|Z,f|Z'} === L)
Y = PP_K^(1,3); p = point Y;
assert(rank HH^0 normalSheaf Y == 12 and rank HH^0 normalSheafVanishingAlong(p,Y,ambient Y) == 10)
///

TEST /// -- test 34 -- Verra fourfolds: recognition, input checks, storage, and cones in arbitrary coordinates
debug SpecialFanoFourfolds;
K = ZZ/65521;
X = verraFourfold random({{1,1},{1,0}},0_(PP_K^{2,2}));
V = ambientFivefold X;
assert(instance(X,VerraFourfold) and fourfoldTypeId X == 4 and degree surface X == 3 and instance(random X,VerraFourfold))
X' = value toExternalString X;
assert(instance(X',VerraFourfold) and discriminant X' == discriminant X)
R = ring ambient V; g = map(R,R,(vars R) * random(K^10,K^10));
(S1,X1,V1) = toSequence apply({surface X,X,V}, Z -> projectiveVariety g ideal Z);
Y = verraFourfold(S1,X1);
assert(instance(Y,VerraFourfold) and ambientFivefold Y == V1 and instance(specialFourfold(S1,X1),VerraFourfold) and instance(specialFourfold(S1,V1),VerraFourfold))
assert(discriminant Y == discriminant X)
p = vertexOfConeOverP2xP2 V1;
assert(try (verraFourfold(S1,V1 * random(2,S1 + p),V1); false) else true)
l = matrix{flatten entries gens ideal point V1};
X2 = V1 * projectiveVariety ideal(l * random(K^9,K^9) * transpose l);
S2 = X2 * random({2:{1}},0_X2);
assert(dim singularLocus branchDivisor verraFourfold(S2,X2,V1,InputCheck=>0) >= 0 and (try (verraFourfold(S2,X2,V1); false) else true))
assert instance(specialFourfold(S1 % V1),VerraFourfold)
Z = fanoFourfold(12,7,CoefficientRing=>K); -- same numerical invariants of a Verra fourfold
assert(not instance(specialFourfold(Z * random({2:{1}},0_Z),Z,InputCheck=>0),VerraFourfold))
///

TEST /// -- test 35 -- parameter count of a doubly special cubic fourfold
X = specialFourfold "DSCF-2";
(S,P) = surfaces X;
assert(rank HH^0 normalSheaf(S,X) == 5 and rank HH^0 normalSheafVanishingAlong(P,S+P,X) == 4)
assert(parameterCount X == (1, (22, 36, 4)))
///

TEST /// -- test 36 -- double cover, covering involution, branch divisor, quadric fibrations, and discriminant of a Verra fourfold
K = ZZ/65521;
X = verraFourfold random({{1,1},{1,0}},0_(PP_K^{2,2}));
f = doubleCover X;
iota = coveringInvolution X;
assert(iota * iota == 1 and iota * f == f)
S' = iota surface X;
assert(f^* (f surface X) == surface X + S')
X' = verraFourfold(S',projectiveVariety ring X);
assert(source doubleCover X' === X' and source coveringInvolution X' === X')
assert(dim branchDivisor X == 3 and dim singularLocus branchDivisor X == -1)
(h1,h2) = quadricFibrations X;
assert(source h1 === X and source h2 === X and dim discriminant h1 == 1 and degree discriminant h1 == 6 and degree discriminant h2 == 6)
assert(quadricFibration X === h2 and discriminant X == 20)
///

TEST /// -- test 37 -- Verra fourfolds from plane representations, and search for new examples
debug SpecialFanoFourfolds;
K = ZZ/65521;
X = verraFourfold surface({[1,2],3:(0,1)},K);
assert(sectionalGenus surface X == 1 and discriminant X == 24)
assert(recognize X == "VERRA-V1-5" and fourfoldID X == 5)
T = surface({[1,2]},K);
Y = verraFourfold T;
assert(degrees surface Y == {({2},27)} and discriminant Y == 48)
assert(recognize Y == "VERRA-V1-25" and fourfoldID Y == 25)
assert((doubleCover Y) surface Y == T and degree surface Y == degree T and not isSubset(vertexOfConeOverP2xP2 ambientFivefold Y,surface Y))
assert(try (verraFourfold image planeRepresentationMap((2,2),{},K,{2,2}); false) else true)
assert match("not contained in any quadric section",examinePlaneRepresentation((2,3),{(1,1)},K))
assert(try (verraFourfold surface({[2,3],(1,1)},K); false) else true)
examplesPath = temporaryFileName();
F = temporaryFileName();
V = first coneDiagramOverP2xP2 PP_K^{2,2};
n = apply({V,ideal vertexOfConeOverP2xP2 V},Z -> #keys Z.cache);
L = discoverVerraFourfolds(1,1,"File"=>F);
assert(#L == 2 and sort L == sort apply(select(availableExamples(),e -> first e === 4),last) and all(L,e -> match(e,get(F | ".txt"))))
assert(apply({V,ideal vertexOfConeOverP2xP2 V},Z -> #keys Z.cache) == n)
assert(#discoverVerraFourfolds(1,1,"RationalSectionOnly"=>true) == 0 and #(memoizeValues exampleMem) == 0)
A = localExamplesArchive();
X0 = example(first A_4,4,Verbose=>false);
assert(A_4 == L and (surface X0).cache#?"FiniteNumberOfNodes" and numberNodes surface X0 == 0 and discriminant X0 == 20)
///

TEST /// -- test 38 -- Fano map, associated K3 surface, and storage of Verra fourfolds with a rational section
debug SpecialFanoFourfolds;
K = ZZ/65521;
X = verraFourfold surface({[1,2]},K);
mu = fanoRationalMap(X,Verbose=>true);
assert(dim ambient target mu == 5 and degree image mu == 3 and rationalMap fanoMap X === mu)
E = polarizedK3surface(X,Verbose=>true);
assert(computationStatus X == 3)
T = polarizedK3surface(E,Verbose=>true);
assert(T === E and discriminant X == 48 and det latticeMatrix T == -48 and genus T == 5 and computationStatus X == 4)
(mu',U,C,f) = building associatedK3surface X;
assert(mu' === mu and degree U == 8 and sectionalGenus U == 5 and degree image f == 8)
W = mirrorFourfold X;
assert(instance(W,CubicFourfold) and surface W === U and mirrorFourfold W === X and match("Mirror fourfold",toString net describe X))
X' = value toExternalString X;
assert(det latticeMatrix polarizedK3surface polarizedK3surface X' == -48 and degree associatedK3surface X' == 8)
Y = verraFourfold random({{1,1},{1,0}},0_(PP_K^{2,2}));
assert(quadricFibration Y === last quadricFibrations Y and degree image fanoRationalMap Y == 11)
///

TEST /// -- test 39 -- rational surfaces with listed base points, in PP^n and in PP^n x PP^m
K = ZZ/65521;
S = surface({[4],2:1,2:2},K);
S' = surface({4,2,2},K);
assert(dim ambient S == dim ambient S' and degree S == degree S' and sectionalGenus S == sectionalGenus S')
T = surface({[1,2],(0,1),2:(0,1)},K,ambient=>{2,3});
assert(dim T == 2 and shape T == {2,3} and T.cache#"PlaneRepresentation" == ((1,2),{(0,1),(0,1),(0,1)}))
assert(try (surface({[1,2],(0,1)},K,NumNodes=>1); false) else true)
assert(try (surface({[1,2],(0,1,1)},K); false) else true)
///

TEST /// -- test 40 -- parameter count of Verra fourfolds via plane representations
X = verraFourfold surface({[1,2],3:(0,1)},ZZ/65521);
assert(parameterCount(X,Verbose=>true) === (1,(27,21,3)))
assert match("Parameter count: 1 = 45 - \\(21 \\+ 26 - 3\\)",toString net describe X)
X' = new HodgeSpecialFourfold from X;
assert(class X' === HodgeSpecialFourfold and parameterCount X' === (1,(27,21,3)))
///

TEST /// -- test 41 -- hypersurfaces of bidegree (2,2) in PP^2 x PP^3: discriminant, parameter count, and lattice of the double plane
debug SpecialFanoFourfolds;
X = specialFourfold surface({[1,2],3:(0,1)},ZZ/33331,ambient=>{2,3});
assert(instance(X,Bidegree22Fourfold) and discriminant X == 36 and parameterCount X === (3,(41,17,1)))
assert(doublePlaneLattice X == matrix{{2,10},{10,32}})
X' = value toExternalString X;
assert(X'.cache#?(surface X',"DoublePlaneCurves") and doublePlaneLattice X' == matrix{{2,10},{10,32}})
assert match("Lattice <D,A> of the double plane",toString net describe X)
assert(try (fanoMap X; false) else true)
///

TEST /// -- test 42 -- hypersurfaces of bidegree (2,2) in PP^2 x PP^3: associated Horikawa surface
X = specialFourfold surface({[1,2],3:(0,1)},ZZ/33331,ambient=>{2,3});
E = associatedHorikawaSurface(X,Verbose=>true);
assert(instance(E,WeightedProjectiveVariety) and dim E == 2 and degrees ring ambient E === {{1},{1},{1},{4}} and degrees E === {({8},1)})
(CD,CA) = basis E;
assert(dim CD == 1 and dim CA == 1 and isSubset(CD,E) and isSubset(CA,E))
assert(try (building E; false) else true)
f = map(E,-1,1);
assert(dim target f == 6 and isSubset(f point E,target f))
assert(try (map(E,-2,1); false) else true)
assert match("Associated Horikawa surface",toString net describe X)
///

TEST /// -- test 43 -- rational surfaces in Grassmannians of lines
K = ZZ/33331;
G = GG(K,1,4);
S = surface({3,1},G,(5,3));
assert(dim S == 2 and degree S == 8 and sectionalGenus S == 1 and isSubset(S,G) and S.cache#"linear system on PP^2" == {3,1})
X = specialFourfold S;
assert(instance(X,GushelMukaiFourfold) and discriminant X == 34 and last cycleClass X === (5,3) and (surface X).cache#"linear system on PP^2" == {3,1})
T = surface({[4],8:1},G,(5,3));
assert(degree T == 8 and sectionalGenus T == 3 and dim linearSpan T == 6 and T.cache#"linear system on PP^2" == {4,8})
U = surface({2},G);
assert(degree U == 4 and toString cycleClass U == "3*s_(3,1)+s_(2,2)")
V = surface({3,1},GG(K,1,5));
assert(dim V == 2 and degree V == 8 and dim ambient V == 14 and toString cycleClass V == "6*s_(4,2)+2*s_(3,3)")
assert(try (surface({4,8},G,(6,2)); false) else true)
assert(try (surface({3,1},G,(4,3)); false) else true)
///

TEST /// -- test 44 -- birational maps to dual Gushel-Mukai fourfolds
debug SpecialFanoFourfolds
setRandomSeed 0;
X = gushelMukaiFourfold("cubic scroll",ZZ/33331);
L = dualRandomLine X;
assert(dim L == 1 and degree L == 1 and isSubset(L,X))
f = toDualFourfold(X,L);
Y = target f;
assert(source f === X and dim Y == 4 and degree Y == 10)
p = point X;
assert((inverse f) f p == p)
q = point Y;
assert(f (inverse f) q == q)
g = toDualFourfold Y;
assert(dim target g == 4 and degree target g == 10)
assert(try (toDualFourfold(X,random({{1},{1},{1},{1},{1},{1},{1}},0_(ambient X))); false) else true)
///

TEST /// -- test 45 -- Lagrangian data and count of parameters in the period domain
setRandomSeed 0;
X = gushelMukaiFourfold("cubic scroll",ZZ/33331);
L = lagrangianData X;
assert(L === lagrangianData X and rank matrix L == 10)
assert(parameterCount L == (1,(44,54)))
assert match("Parameter count in the period domain: 1 = 20 - \\(54 - 35\\)",toString net describe X)
X' = value toExternalString X;
assert(X'.cache#?(surface X',"periodParameterCount") and parameterCount lagrangianData X' == (1,(44,54)))
Y = target toDualFourfold X;
assert(rank matrix lagrangianData Y == 10)
assert(try (parameterCount lagrangianData Y; false) else true)
///
