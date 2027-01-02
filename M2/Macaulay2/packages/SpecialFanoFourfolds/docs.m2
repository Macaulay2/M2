
------------------------------------------------------------------------
---------------------------- Documentation -----------------------------
------------------------------------------------------------------------

beginDocumentation()

document {Key => SpecialFanoFourfolds,
Headline => "A package for working with Hodge-special fourfolds",
PARA {"This package contains several tools related to the rationality problem for cubic fourfolds, Gushel-Mukai fourfolds, and some other special Fano fourfolds. See ",HREF{"https://arxiv.org/abs/2204.11518","arXiv:2204.11518"}," for some applications."},

SUBSECTION "Version History", UL {
{"v. 1.0 (Oct 2019) - Initial version."},
{"v. 2.7.1 (May 2023) - Updates and improvements."},
{"v. 2.8 (Apr 2026) - Updates and new features."},
{"v. 2.8.1 (Nov 2026) - Added support for doubly special cubic fourfolds."},
{"v. 2.8.2 (Dec 2026) - Added support for Verra fourfolds and for hypersurfaces of bidegree (2,2) in P^2 x P^3."},
{"v. 2.8.3 (Jan 2027) - Updates for Gushel-Mukai fourfolds, including the construction of surfaces in Grassmannians of lines."}},
PARA {"The following papers have made use of this package."},
References => UL{
{"G. Staglianò, ",EM"Rational surfaces in fourfolds of bidegree (2,2) and their associated double planes",", available at ",HREF{"https://arxiv.org/abs/2612.36481","arXiv:2612.36481"}," (2026)."},
{"G. Staglianò, ",EM"Rational surfaces in Verra fourfolds and their associated K3 surfaces",", available at ",HREF{"https://arxiv.org/abs/2612.19960","arXiv:2612.19960"}," (2026)."},
{"F. Russo and G. Staglianò, ",EM"Some rational cubic fourfolds containing a plane and their associated K3 surfaces",", available at ",HREF{"https://arxiv.org/abs/2611.40083","arXiv:2611.40083"}," (2026)."},
{"F. Russo and G. Staglianò, ",EM"On complete intersections of three quadrics in P^7",", available at ",HREF{"https://arxiv.org/abs/2312.01773","arXiv:2312.01773"}," (2023)."},
{"M. Hoff and G. Staglianò, ",EM"Explicit constructions of K3 surfaces and unirational Noether-Lefschetz divisors",", available at ",HREF{"https://arxiv.org/abs/2110.15819","arXiv:2110.15819"}," (2021)."},
{"G. Staglianò, ",EM"Some new rational Gushel fourfolds",", available at ",HREF{"https://arxiv.org/abs/2003.07809","arXiv:2003.07809"}," (2020)."},
{"G. Staglianò, ",EM"On some families of Gushel-Mukai fourfolds",", available at ",HREF{"https://arxiv.org/abs/2002.07026","arXiv:2002.07026"}," (2020)."},
{"M. Hoff and G. Staglianò, ",EM"New examples of rational Gushel-Mukai fourfolds",", available at ",HREF{"https://arxiv.org/abs/1910.12838","arXiv:1910.12838"}," (2020)."},
{"F. Russo and G. Staglianò, ",EM"Trisecant Flops, their associated K3 surfaces and the rationality of some Fano fourfolds",", available at ",HREF{"https://arxiv.org/abs/1909.01263","arXiv:1909.01263"}," (2020)."},
{"F. Russo and G. Staglianò, ",EM"Explicit rationality of some cubic fourfolds",", available at ",HREF{"https://arxiv.org/abs/1811.03502","arXiv:1811.03502"}," (2019)."},
{"F. Russo and G. Staglianò, ",EM"Congruences of 5-secant conics and the rationality of some admissible cubic fourfolds",", available at ",HREF{"https://arxiv.org/abs/1707.00999","arXiv:1707.00999"}," (2018)."}}}

document {Key => {GushelMukaiFourfold},
Headline => "the class of all special Gushel-Mukai fourfolds",
PARA{"The general type of Gushel-Mukai fourfold (called ",EM "ordinary",") can be realized as the intersection of a smooth del Pezzo fivefold ", TEX///$\mathbb{G}(1,4)\cap\mathbb{P}^8\subset \mathbb{P}^8$///, " with a quadric hypersurface in ", TEX///$\mathbb{P}^8$///, ". A Gushel-Mukai fourfold is said to be ", EM"special", " if it contains a surface whose cohomology class ", EM "does not come", " from the Grassmannian ", TEX///$\mathbb{G}(1,4)$///, ". The special Gushel-Mukai fourfolds are parametrized by a countable union of (not necessarily irreducible) hypersurfaces in the corresponding moduli space, labelled by the integers ", TEX///$d \geq 10$///, " with ", TEX///$d = 0, 2, 4\ ({mod}\ 8)$///, "; the number ",TEX///$d$///," is called the discriminant of the fourfold. For precise definition and results, we refer mainly to the paper ", HREF{"https://arxiv.org/abs/1302.1398", "Special prime Fano fourfolds of degree 10 and index 2"}, ", by O. Debarre, A. Iliev, and L. Manivel."},
PARA{"An object of the class ", TO GushelMukaiFourfold, " is basically represented by a pair ", TEX///(S,X)///, ", where ", TEX///$X$///, " is a Gushel-Mukai fourfold and ", TEX///$S$///, " is a surface contained in ", TEX///$X$///, ".  The main constructor for the objects of the class is the function ", TO gushelMukaiFourfold,"."},
SeeAlso => {(discriminant,GushelMukaiFourfold)}}

document {Key => {(discriminant, CubicFourfold), (discriminant, HodgeSpecialFourfold)},
Headline => "discriminant of a special cubic fourfold",
Usage => "discriminant X",
Inputs => {"X" => CubicFourfold},
Outputs => {ZZ => {"the discriminant of ", TEX///$X$///}},
PARA{"This calculation passes through the determination of the topological Euler characteristic of the surface contained in the fourfold, which is obtained thanks to the functions ", TO EulerCharacteristic, " and ", TO Euler, " (the option ", TT "Algorithm", " allows you to select the method)."},
EXAMPLE {"X = cubicFourfold \"quintic del Pezzo surface\";", "discriminant X"},
SeeAlso => {(discriminant, GushelMukaiFourfold)}}

document {Key => {(discriminant, GushelMukaiFourfold)},
Headline => "discriminant of a special Gushel-Mukai fourfold",
Usage => "discriminant X",
Inputs => {"X" => GushelMukaiFourfold},
Outputs => {ZZ => {"the discriminant of ", TEX///$X$///}},
PARA{"This function applies a formula given in Section 7 of the paper ", HREF{"https://arxiv.org/abs/1302.1398", "Special prime Fano fourfolds of degree 10 and index 2"}, ", obtaining the data required through the functions ", TO cycleClass, ", ", TO EulerCharacteristic, " and ", TO Euler, " (the option ", TT "Algorithm", " allows you to select the method)."},
EXAMPLE {"X = gushelMukaiFourfold \"tau-quadric\";", "discriminant X"},
SeeAlso => {(discriminant, CubicFourfold)}}

undocumented{(describe, GushelMukaiFourfold)}

document {Key => {Verbose, [cubicFourfold, Verbose], [gushelMukaiFourfold, Verbose], [verraFourfold, Verbose], [mirrorFourfold, Verbose], [specialFourfold, Verbose], [parameterCount, Verbose],  [associatedK3surface, Verbose], [associatedHorikawaSurface, Verbose], [polarizedK3surface, Verbose], [detectCongruence, Verbose], [trisecantFlop, Verbose], [example, Verbose], [texTables, Verbose]},
Headline => "request verbose feedback"}

document {Key => {InputCheck, [cubicFourfold, InputCheck], [gushelMukaiFourfold, InputCheck], [verraFourfold, InputCheck], [specialFourfold, InputCheck]},
Headline => "how much of the input is checked",
PARA{"This option of the constructors of special fourfolds takes an integer ", TT"i >= -1", " (the default value is 1): the larger ", TT"i", " is, the more checks are done on the input, and the more expensive they are. Roughly: with ", TT"i = -1", " nothing is checked; with ", TT"i = 0", " only basic properties are checked, for instance that the surface is contained in the fourfold; with ", TT"i = 1", " also the smoothness of the fourfold is checked; higher values add checks mainly on the singularities and on the irreducibility of the surface."}}

document {Key => {gushelMukaiFourfold, (gushelMukaiFourfold, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety), (gushelMukaiFourfold, Ideal, Ideal)},
Headline => "make a special Gushel-Mukai fourfold",
Usage => "gushelMukaiFourfold(S,X)",
Inputs => {"S" => EmbeddedProjectiveVariety => {"a smooth irreducible surface ", TEX///$S\subset\mathbb{P}^8$///}, "X" => EmbeddedProjectiveVariety => {"a smooth prime Fano fourfold ", TEX///$X\subset \mathbb{P}^8$///, " of degree 10 and sectional genus 6, which contains the surface ", TEX///$S$///}},
Outputs => {GushelMukaiFourfold => {"the special Gushel-Mukai fourfold corresponding to the pair ", TEX///$(S,X)$///}},
PARA{"In the following example, we define a Gushel-Mukai fourfold containing a so-called ", TEX///$\tau$///, "-quadric."},
EXAMPLE {"K = ZZ/33331; x := gens ring PP_K^8;", "S = projectiveVariety ideal(x_6-x_7, x_5, x_3-x_4, x_1, x_0-x_4, x_2*x_7-x_4*x_8);", "X = projectiveVariety ideal(x_4*x_6-x_3*x_7+x_1*x_8, x_4*x_5-x_2*x_7+x_0*x_8, x_3*x_5-x_2*x_6+x_0*x_8+x_1*x_8-x_5*x_8, x_1*x_5-x_0*x_6+x_0*x_7+x_1*x_7-x_5*x_7, x_1*x_2-x_0*x_3+x_0*x_4+x_1*x_4-x_2*x_7+x_0*x_8, x_0^2+x_0*x_1+x_1^2+x_0*x_2+2*x_0*x_3+x_1*x_3+x_2*x_3+x_3^2-x_0*x_4-x_1*x_4-2*x_2*x_4-x_3*x_4-2*x_4^2+x_0*x_5+x_2*x_5+x_5^2+2*x_0*x_6+x_1*x_6+2*x_2*x_6+x_3*x_6+x_5*x_6+x_6^2-3*x_4*x_7+2*x_5*x_7-x_7^2+x_1*x_8+x_3*x_8-3*x_4*x_8+2*x_5*x_8+x_6*x_8-x_7*x_8);", "F = gushelMukaiFourfold(S,X);", "describe F", "assert(F == X)"},
SeeAlso => {(gushelMukaiFourfold, EmbeddedProjectiveVariety), (gushelMukaiFourfold, String, Ring), specialFourfold}}

document {Key => {(gushelMukaiFourfold, EmbeddedProjectiveVariety),(gushelMukaiFourfold, Ideal)},
Headline => "random special Gushel-Mukai fourfold",
Usage => "gushelMukaiFourfold S
gushelMukaiFourfold (S%Y)",
Inputs => {"S" => EmbeddedProjectiveVariety => {"a smooth irreducible surface ",TEX///$S$///," which is a ",TO2{(symbol %,MultiprojectiveVariety,MultiprojectiveVariety),"subvariety"}," of a del Pezzo fivefold/sixfold ",TEX///$Y$///,"; alternatively, you can pass the ideal of ",TEX///$S$///," in ",TEX///$Y$///," (e.g., an ideal in the ring ", TO Grass, TEX///$(1,4)$///, ")"}},
Outputs => {GushelMukaiFourfold => {"a random special Gushel-Mukai fourfold containing the given surface"}},
EXAMPLE {"Y = GG(ZZ/33331,1,4);", "-- cubic scroll in G(1,4)"|newline|"S = schubertCycle({2,0},Y) * schubertCycle({1,0},Y) * schubertCycle({1,0},Y);", "X = gushelMukaiFourfold S;", "discriminant X"},
SeeAlso => {(gushelMukaiFourfold, String, Ring),(symbol %,MultiprojectiveVariety,MultiprojectiveVariety),(surface, VisibleList, GrassmannianVariety, VisibleList)}}

document {Key => {(gushelMukaiFourfold, String, Ring), (gushelMukaiFourfold, String)},
Headline => "random special Gushel-Mukai fourfold of a given type",
Usage => "gushelMukaiFourfold(n,K)
gushelMukaiFourfold n",
Inputs => {"n" => String => {"the name of some known type of Gushel-Mukai fourfolds"}, "K" => {"the coefficient ring"}},
Outputs => {GushelMukaiFourfold => {"a random special Gushel-Mukai fourfold of the indicated type over ",TT"K"}},
EXAMPLE {"X = gushelMukaiFourfold(\"cubic scroll\",ZZ/65521);", "describe X"},
PARA{"For ", TEX///$1\leq i\leq 39$///, ", the string ", TT"\"GM-i\"", " gives a random fourfold of the family with ID ", TEX///$i$///, " (the ID shown by ", TT"describe", "), constructed from scratch from the plane presentation of its surface, see ", TO (surface, VisibleList, GrassmannianVariety, VisibleList), ". The same strings are accepted by ", TO specialFourfold, "."},
EXAMPLE {"Y = gushelMukaiFourfold(\"GM-34\",ZZ/65521);", "describe Y"},
References => UL{
{"O. Debarre, A. Iliev, and L. Manivel, ",EM"Special prime Fano fourfolds of degree 10 and index 2",", available at ",HREF{"https://arxiv.org/abs/1302.1398","arXiv:1302.1398"}," (2014)."},
{"G. Staglianò, ",EM"On some families of Gushel-Mukai fourfolds",", available at ",HREF{"https://arxiv.org/abs/2002.07026","arXiv:2002.07026"}," (2020)."}},
SeeAlso => {(gushelMukaiFourfold, EmbeddedProjectiveVariety), GMtables}}

document {Key => {toGrass, (toGrass, GushelMukaiFourfold)},
Headline => "Gushel morphism from a GM fourfold to GG(1,4)",
Usage => "toGrass X",
Inputs => {"X" => GushelMukaiFourfold},
Outputs => {RationalMap => {"a linear morphism from ", TEX///$X$///, " into the ",TO2{GrassmannianVariety,"Grassmannian"}," ", TEX///$\mathbb{G}(1,4)\subset\mathbb{P}^9$///, ", Plücker embedded, which is an embedding when ",TEX///$X$///," is of ordinary type"}},
EXAMPLE {"x := gens ring PP_(ZZ/33331)^8;", "X = gushelMukaiFourfold(ideal(x_6-x_7, x_5, x_3-x_4, x_1, x_0-x_4, x_2*x_7-x_4*x_8), ideal(x_4*x_6-x_3*x_7+x_1*x_8, x_4*x_5-x_2*x_7+x_0*x_8, x_3*x_5-x_2*x_6+x_0*x_8+x_1*x_8-x_5*x_8, x_1*x_5-x_0*x_6+x_0*x_7+x_1*x_7-x_5*x_7, x_1*x_2-x_0*x_3+x_0*x_4+x_1*x_4-x_2*x_7+x_0*x_8, x_0^2+x_0*x_1+x_1^2+x_0*x_2+2*x_0*x_3+x_1*x_3+x_2*x_3+x_3^2-x_0*x_4-x_1*x_4-2*x_2*x_4-x_3*x_4-2*x_4^2+x_0*x_5+x_2*x_5+x_5^2+2*x_0*x_6+x_1*x_6+2*x_2*x_6+x_3*x_6+x_5*x_6+x_6^2-3*x_4*x_7+2*x_5*x_7-x_7^2+x_1*x_8+x_3*x_8-3*x_4*x_8+2*x_5*x_8+x_6*x_8-x_7*x_8));", "toGrass X", "show oo"},
SeeAlso => {(toGrass, EmbeddedProjectiveVariety), (symbol ===>, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety)}}

document {Key => {(toGrass, EmbeddedProjectiveVariety)},
Headline => "embedding of an ordinary Gushel-Mukai fourfold or a del Pezzo variety into GG(1,4)",
Usage => "toGrass X",
Inputs => {"X" => EmbeddedProjectiveVariety => {"an ordinary Gushel-Mukai fourfold, or a del Pezzo variety of dimension at least 4 (e.g., a sixfold projectively equivalent to ", TEX///$\mathbb{G}(1,4)\subset\mathbb{P}^9$///,")"}},
Outputs => {RationalMap => {"an embedding of ", TEX///$X$///, " into the ",TO2{GrassmannianVariety,"Grassmannian"}," ", TEX///$\mathbb{G}(1,4)\subset\mathbb{P}^9$///, ", Plücker embedded"}},
EXAMPLE {"x = gens ring PP_(ZZ/33331)^8;", "X = projectiveVariety ideal(x_4*x_6-x_3*x_7+x_1*x_8, x_4*x_5-x_2*x_7+x_0*x_8, x_3*x_5-x_2*x_6+x_0*x_8+x_1*x_8-x_5*x_8, x_1*x_5-x_0*x_6+x_0*x_7+x_1*x_7-x_5*x_7, x_1*x_2-x_0*x_3+x_0*x_4+x_1*x_4-x_2*x_7+x_0*x_8);", "toGrass X", "show oo"},
SeeAlso => {(toGrass,GushelMukaiFourfold), (symbol ===>, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety)}}

document {Key => {toDualFourfold, (toDualFourfold, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety), (toDualFourfold, EmbeddedProjectiveVariety)},
Headline => "birational map from a Gushel-Mukai fourfold to a dual fourfold",
Usage => "toDualFourfold(X,L)
toDualFourfold X",
Inputs => {"X" => EmbeddedProjectiveVariety => {"an ordinary Gushel-Mukai fourfold, for instance a ", TO GushelMukaiFourfold, " of ordinary type"}, "L" => EmbeddedProjectiveVariety => {"a line contained in ", TEX///$X$///, "; if it is omitted, a suitable line is chosen at random, which requires a finite coefficient field"}},
Outputs => {RationalMap => {"a birational map from ", TEX///$X$///, " to a dual Gushel-Mukai fourfold, defined by quadrics, whose inverse is also defined by quadrics"}},
PARA{"The line ", TEX///$L$///, " parametrizes a pencil of lines of ", TEX///$\mathbb{P}^4=\mathbb{P}(V_5)$///, " through a point ", TEX///$c$///, ". Suppose that the lines through ", TEX///$c$///, " parametrized by ", TEX///$X$///, " form two lines, one of which is ", TEX///$L$///, ". If ", TEX///$(V_6,V_5,A)$///, " are the Lagrangian data of ", TEX///$X$///, ", then ", TEX///$(V_6^\vee,c^\perp,A^\perp)$///, " are the Lagrangian data of a dual fourfold ", TEX///$X_c$///, ", and the construction of Proposition 4.13 in the paper ", HREF{"https://arxiv.org/abs/1510.05448","Gushel-Mukai varieties: classification and birationalities"}, ", by O. Debarre and A. Kuznetsov, gives a birational map from ", TEX///$X$///, " to ", TEX///$X_c$///, ". This function computes this map explicitly and checks that it is inverse to the quadratic map in the opposite direction. The target is returned without a marked surface, together with its embedding into ", TEX///$\mathbb{G}(1,4)$///, ", so that the function can be applied to it again. If ", TEX///$X$///, " is a special fourfold of discriminant ", TEX///$d\equiv 2$///, " mod 8, the period of ", TEX///$X_c$///, " lies in the other of the two divisors of discriminant ", TEX///$d$///, "."},
EXAMPLE {"X = specialFourfold surface({3,1},GG(ZZ/33331,1,4),(5,3));", "describe X", "f = toDualFourfold X;", "Y = target f", "p = point X;", "assert((inverse f) f p == p)"},
SeeAlso => {(toGrass, EmbeddedProjectiveVariety), LagrangianData}}

document {Key => {LagrangianData, lagrangianData, (lagrangianData, EmbeddedProjectiveVariety), (matrix, LagrangianData)},
Headline => "Lagrangian data of a Gushel-Mukai fourfold",
Usage => "lagrangianData X
matrix lagrangianData X",
Inputs => {"X" => EmbeddedProjectiveVariety => {"an ordinary Gushel-Mukai fourfold, for instance a ", TO GushelMukaiFourfold, " of ordinary type"}},
Outputs => {LagrangianData => {"the Lagrangian data ", TEX///$(V_6,V_5,A)$///, " of ", TEX///$X$///}},
PARA{"Write ", TEX///$X$///, " as the intersection of ", TEX///$G=\mathbb{G}(1,\mathbb{P}(V_5))\subset\mathbb{P}(U)$///, ", where ", TEX///$U=\bigwedge^2V_5$///, ", with a hyperplane ", TEX///$\omega^tw=0$///, " and a quadric ", TEX///$w^tQw=0$///, ", and let ", TEX///$V_6=V_5\oplus\langle e\rangle$///, ". In ", TEX///$\bigwedge^3V_6=(e\wedge U)\oplus U^\vee$///, " the Lagrangian subspace associated with ", TEX///$X$///, " is ", TEX///$A=\{(w,-Qw+\mu\omega)\mid \omega^tw=0\}$///, ", see Theorem 3.2 in ", HREF{"https://doi.org/10.4171/EMSS/125","Gushel-Mukai varieties"}, ", by O. Debarre. The period of ", TEX///$X$///, " depends only on ", TEX///$A$///, " up to projectivities of ", TEX///$\mathbb{P}(V_6)$///, ", and these Lagrangian subspaces form a space of dimension ", TEX///$55-35=20$///, ", an open subset of the period domain. Thus ", TEX///$A$///, " represents the image of ", TEX///$X$///, " in the period domain, see ", TO (parameterCount, LagrangianData), "."},
PARA{"The function ", TT "matrix", " returns a ", TEX///$20\times 10$///, " matrix whose columns span ", TEX///$A$///, ", in the basis of the vectors ", TEX///$e_i\wedge e_j\wedge e_k$///, ", ", TEX///$0\le i<j<k\le 5$///, ", in lexicographic order, where ", TEX///$V_5=\langle e_0,\ldots,e_4\rangle$///, " and ", TEX///$e=e_5$///, "."},
EXAMPLE {"X = specialFourfold surface({3,1},GG(ZZ/33331,1,4),(5,3));", "L = lagrangianData X", "A = matrix L;", "rank A"},
SeeAlso => {(parameterCount, LagrangianData), toDualFourfold}}

undocumented{(toString, LagrangianData), (net, LagrangianData), (texMath, LagrangianData)}

document {Key => {(parameterCount, LagrangianData)},
Headline => "count of parameters in the period domain of GM fourfolds",
Usage => "parameterCount L",
Inputs => {"L" => LagrangianData => {"the Lagrangian data of an ordinary ", TO GushelMukaiFourfold, " ", TEX///$X$///, " containing a surface ", TEX///$S$///, ", where ", TEX///$Y$///, " is the del Pezzo fivefold containing ", TEX///$X$///}},
Outputs => {ZZ => {"an upper bound for the codimension in the period domain of the image of the locus of GM fourfolds that contain a surface belonging to the same irreducible component of the Hilbert scheme of ", TEX///$Y$///, " that contains ", TEX///$[S]$///}, Sequence => {"a pair of integers ", TEX///$(\dim\mathcal{Q}_S,\bar\kappa)$///, " explained below"}},
PARA{"The function first calls ", TO (parameterCount, GushelMukaiFourfold), ", which checks in particular that ", TEX///$h^1(N_{S/Y})=0$///, " and that ", TEX///$S$///, " lies on the expected number of quadrics of ", TEX///$Y$///, ". Keeping the hyperplane of ", TEX///$X=Y\cap Q$///, " fixed, which is no loss of generality, the first-order deformations of ", TEX///$X$///, " containing a deformation of ", TEX///$S$///, " are given by the quadrics ", TEX///$Q'$///, " with ", TEX///$Q'|_S=-\nu(Q)$///, " for some ", TEX///$\nu\in H^0(N_{S/Y})$///, ". They form a space ", TEX///$\mathcal{Q}_S$///, " of dimension ", TEX///$45-c$///, ", where ", TEX///$c$///, " is the first output of ", TT "parameterCount X", ". By the formula recalled in ", TO LagrangianData, ", the derivative of ", TEX///$A$///, " in the direction ", TEX///$Q'$///, " is the symmetric form induced by ", TEX///$Q'$///, " on ", TEX///$A$///, ". The integer ", TEX///$\bar\kappa$///, " is the dimension of the span of these forms and of the tangent space to the orbit of ", TEX///$A$///, " under ", TEX///$PGL(V_6)$///, ", which has dimension 35, inside the 55-dimensional space of symmetric forms on ", TEX///$A$///, ". Thus the image of the family in the period domain has dimension at least ", TEX///$\bar\kappa-35$///, ", and the first output is ", TEX///$20-(\bar\kappa-35)=55-\bar\kappa$///, "."},
PARA{"In the following example the fourfolds containing a cubic scroll form a divisor in the moduli space, and their image in the period domain is a divisor."},
EXAMPLE {"G = GG(ZZ/33331,1,4);", "S = (schubertCycle({2,0},G) * random({{1},{1}},0_G))%G", "X = gushelMukaiFourfold S;", "parameterCount(lagrangianData X,Verbose=>true)"},
PARA{"For the fourfolds ", TT "specialFourfold \"GM-31\"", " and ", TT "specialFourfold \"GM-34\"", " this function returns 1, while ", TO (parameterCount, GushelMukaiFourfold), " returns 2 and 5, respectively. So these families are not divisors in the moduli space, but their images in the period domain are divisors."},
SeeAlso => {(parameterCount, GushelMukaiFourfold), LagrangianData}}

undocumented{(cycleClass, GushelMukaiFourfold)}

document {Key => {GMtables, (GMtables, ZZ, Ring), (GMtables, ZZ), [GMtables, Verify]},
Headline => "make examples of reducible subschemes of P^5",
Usage => "GMtables(i,K)",
Inputs => {"i" => ZZ => {"an integer between 1 and 21"}, "K" => Ring => {"the coefficient ring"}},
Outputs => {{"a triple of ",TO2{EmbeddedProjectiveVariety,"varieties"},", ",TEX///$(B,V,C)$///, ", which represents a reducible subscheme of ", TEX///$\mathbb{P}^5$///, ", in accordance with the 21 examples listed in Table 2 of the paper ", HREF{"https://arxiv.org/abs/2002.07026", "On some families of Gushel-Mukai fourfolds"}, "."}},
EXAMPLE {"(B,V,C) := GMtables(1,ZZ/33331)", "B * V == C"},
PARA{"The corresponding example of fourfold reported in Table 1 of the aforementioned paper can be obtained as follows."},
EXAMPLE {"psi = legacyRationalMap(ideal B,Dominant=>2);", "X = gushelMukaiFourfold psi ideal V;"},
PARA{"This is basically the same as doing this:"},
EXAMPLE {"gushelMukaiFourfold(\"1\",ZZ/33331);"},
SeeAlso => {(gushelMukaiFourfold,String,Ring),(gushelMukaiFourfold,Array,Array)}}

undocumented {(GMtables, Ring, String), (GMtables,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety,EmbeddedProjectiveVariety)};

document {Key => {parameterCount, (parameterCount, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety), (parameterCount, HodgeSpecialFourfold)},
Headline => "count of parameters",
Usage => "parameterCount(S,X)",
Inputs => {"S" => EmbeddedProjectiveVariety, "X" => EmbeddedProjectiveVariety => {"such that ", TEX///$S\subseteq X$///}},
Outputs => {{"a count of parameters to estimate the dimensions of the corresponding Hilbert schemes"}},
PARA{"See ",TO (parameterCount, CubicFourfold)," and ", TO (parameterCount, GushelMukaiFourfold)," for more precise applications of this function."},
PARA{"For Verra fourfolds, see ", TO (parameterCount, VerraFourfold), "."},
PARA{"For the image of a family of GM fourfolds in the period domain, see ", TO (parameterCount, LagrangianData), "."},
PARA{"The following calculation shows that the family of complete intersections of three quadrics in ",TEX///$\mathbb{P}^5$///," containing a rational normal quintic curve has codimension 1 in the space of all such complete intersections."},
EXAMPLE {"K = ZZ/33331; S = PP_K^(1,5);", "X = random({{2},{2},{2}},S);", "parameterCount(S,X,Verbose=>true)"},
SeeAlso => {(parameterCount, CubicFourfold), (parameterCount, GushelMukaiFourfold), normalSheaf}}

document {Key => {(parameterCount, CubicFourfold)},
Headline => "count of parameters in the moduli space of cubic fourfolds",
Usage => "parameterCount X",
Inputs => {"X" => CubicFourfold => {"a special cubic fourfold containing a surface ", TEX///$S$///}},
Outputs => {ZZ => {"an upper bound for the codimension in the moduli space of cubic fourfolds of the locus of cubic fourfolds that contain a surface belonging to the same irreducible component of the Hilbert scheme containing ", TEX///$[S]$///}, Sequence => {"the triple of integers: ", TEX///$(h^0(I_{S/P^5}(3)), h^0(N_{S/P^5}), h^0(N_{S/X}))$///}},
PARA{"This function implements a parameter count explained in the paper ", HREF{"https://arxiv.org/abs/1503.05256", "Unirationality of moduli spaces of special cubic fourfolds and K3 surfaces"}, ", by H. Nuer."},
PARA{"Below, we show that the closure of the locus of cubic fourfolds containing a Veronese surface has codimension at most one (hence exactly one) in the moduli space of cubic fourfolds. Then, by the computation of the discriminant, we deduce that the cubic fourfolds containing a Veronese surface describe the Hassett's divisor ", TEX///$\mathcal{C}_{20}$///},
EXAMPLE {"K = ZZ/33331; V = PP_K^(2,2);", "X = cubicFourfold V;", "parameterCount(X,Verbose=>true)", "discriminant X"},
SeeAlso => {(parameterCount, GushelMukaiFourfold), normalSheaf}}

document {Key => {(parameterCount, GushelMukaiFourfold)},
Headline => "count of parameters in the moduli space of GM fourfolds",
Usage => "parameterCount X",
Inputs => {"X" => GushelMukaiFourfold => {"a special GM fourfold containing a surface ", TEX///$S$///, " and contained in a del Pezzo fivefold ", TEX///$Y$///}},
Outputs => {ZZ => {"an upper bound for the codimension in the moduli space of GM fourfolds of the locus of GM fourfolds that contain a surface belonging to the same irreducible component of the Hilbert scheme of ", TEX///$Y$///, " that contains ", TEX///$[S]$///}, Sequence => {"the triple of integers: ", TEX///$(h^0(I_{S/Y}(2)), h^0(N_{S/Y}), h^0(N_{S/X}))$///}},
PARA{"This function implements a parameter count explained in the paper ", HREF{"https://arxiv.org/abs/2002.07026", "On some families of Gushel-Mukai fourfolds"}, "."},
PARA{"Below, we show that the closure of the locus of GM fourfolds containing a cubic scroll has codimension at most one (hence exactly one) in the moduli space of GM fourfolds."},
EXAMPLE {"G = GG(ZZ/33331,1,4);", "S = (schubertCycle({2,0},G) * random({{1},{1}},0_G))%G", "X = gushelMukaiFourfold S;", "parameterCount(X,Verbose=>true)", "discriminant X"},
SeeAlso => {(parameterCount, CubicFourfold), (parameterCount, LagrangianData), normalSheaf}}

document {Key => {normalSheaf, (normalSheaf, EmbeddedProjectiveVariety), (normalSheaf, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety)},
Headline => "normal sheaf of a subvariety",
Usage => "normalSheaf X"|newline|"normalSheaf(X % Y)"|newline|"normalSheaf(X,Y)",
Inputs => {"X" => EmbeddedProjectiveVariety, "Y" => EmbeddedProjectiveVariety => {" such that ",TEX///$X\subset Y$///," (if not given, it is taken to be the ",TO2{ambientVariety,"ambient variety"}," of ",TEX///$X$///,")"}},
Outputs => {CoherentSheaf => {"the normal sheaf ", TEX///$\mathcal{N}_{X, Y}$///, " of ", TEX///$X$///, " in ", TEX///$Y$///, ", that is, the sheaf ", TEX///$\mathcal{H}om(\mathcal{I}_{X,Y}/\mathcal{I}_{X,Y}^2,\mathcal{O}_X)$///}},
PARA{"This function is used in the ", TO2{parameterCount,"count of parameters"}, "."},
EXAMPLE {"X = PP_(ZZ/65521)^(2,2);", "Y = random(2,X);", "N = normalSheaf X;", "N' = normalSheaf(X,Y);", "rank HH^0 N", "rank HH^0 N'"},
SeeAlso => {normalSheafVanishingAlong, parameterCount}}

undocumented {(normalSheaf, MultiprojectiveVariety), (normalSheaf, MultiprojectiveVariety, MultiprojectiveVariety)}

document {Key => {normalSheafVanishingAlong, (normalSheafVanishingAlong, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety)},
Headline => "sections of the normal sheaf vanishing along a subvariety",
Usage => "normalSheafVanishingAlong(X,Y,Z)",
Inputs => {"X" => EmbeddedProjectiveVariety, "Y" => EmbeddedProjectiveVariety => {" such that ",TEX///$X\subseteq Y$///}, "Z" => EmbeddedProjectiveVariety => {" such that ",TEX///$Y\subseteq Z$///}},
Outputs => {CoherentSheaf => {"the sheaf ", TEX///$\mathcal{H}om(\mathcal{I}_{Y,Z}/\mathcal{I}_{Y,Z}^2,\mathcal{I}_{X,Y})$///, ", that is, the subsheaf of the ",TO2{normalSheaf,"normal sheaf"}," ", TEX///$\mathcal{N}_{Y,Z}$///, " of the sections vanishing along ", TEX///$X$///}},
PARA{"Its global sections correspond to the first-order deformations of ", TEX///$Y$///, " in ", TEX///$Z$///, " that keep ", TEX///$X$///, " fixed. When ", TEX///$\mathcal{N}_{Y,Z}$///, " is locally free, this sheaf is ", TEX///$\mathcal{N}_{Y,Z}\otimes\mathcal{I}_{X,Y}$///, "."},
PARA{"In the example below, ", TEX///$Y\subset\mathbb{P}^3$///, " is a twisted cubic curve and ", TEX///$X$///, " is a point on it. Since ", TEX///$\mathcal{N}_{Y,\mathbb{P}^3}\simeq\mathcal{O}_{\mathbb{P}^1}(5)^{\oplus 2}$///, ", we expect ", TEX///$h^0(\mathcal{N}_{Y,\mathbb{P}^3})=12$///, " and ", TEX///$h^0(\mathcal{N}_{Y,\mathbb{P}^3}\otimes\mathcal{I}_{X,Y})=10$///, "."},
PARA{"This function is used in the ", TO2{parameterCount,"count of parameters"}, " for a ", TO2{DoublySpecialCubicFourfold,"cubic fourfold"}, " ", TEX///$X$///, " containing two surfaces ", TEX///$S$///, " and ", TEX///$P$///, ", where ", TEX///$P$///, " is a plane."},
EXAMPLE {"Y = PP_(ZZ/65521)^(1,3);", "X = point Y;", "N = normalSheaf Y;", "N' = normalSheafVanishingAlong(X,Y,ambient Y);", "rank HH^0 N", "rank HH^0 N'"},
SeeAlso => {normalSheaf, parameterCount, DoublySpecialCubicFourfold}}

undocumented {(normalSheafVanishingAlong, MultiprojectiveVariety, MultiprojectiveVariety, MultiprojectiveVariety)}

document {Key => {isAdmissible, (isAdmissible, ZZ), (isAdmissible, CubicFourfold)},
Headline => "whether an integer is admissible (in the sense of the theory of cubic fourfolds)",
Usage => "isAdmissible d",
Inputs => {"d" => ZZ},
Outputs => {Boolean => {"whether ", TEX///$d$///, " is admissible, i.e., it is an even integer ", TEX///$d>6$///, " which is not divisible by 4, 9 or any odd prime congruent to 2 modulo 3"}},
EXAMPLE{"select(150,isAdmissible)"},
SeeAlso => {isAdmissibleGM}}

document {Key => {isAdmissibleGM, (isAdmissibleGM, ZZ), (isAdmissibleGM, GushelMukaiFourfold)},
Headline => "whether an integer is admissible (in the sense of the theory of GM fourfolds)",
Usage => "isAdmissibleGM d",
Inputs => {"d" => ZZ},
Outputs => {Boolean => {"whether ", TEX///$d$///, " is admissible, i.e., it is an integer ", TEX///$d>8$///, " congruent to 2 or 4 modulo 8 such that every odd prime dividing ", TEX///$d$///, " is congruent to 1 modulo 4. In other words, whether a GM fourfold of discriminant ", TT"d", " has an associated K3 surface."}},
EXAMPLE{"select(140,isAdmissibleGM)"},
SeeAlso => {isAdmissible}}

document {Key => {CongruenceOfCurves},
Headline => "the class of all congruences of secant curves to surfaces",
PARA{"Objects of this type are created by ",TO detectCongruence,"."}}

document {Key => {(symbol SPACE, CongruenceOfCurves, EmbeddedProjectiveVariety), (symbol SPACE, CongruenceOfCurves, Ideal)},
Headline => "get the curve of a congruence passing through a point",
Usage => "f(p)",
Inputs => {"f" => CongruenceOfCurves => {"a congruence of curves to a surface inside a variety ", TEX///$Y$///}, "p" => EmbeddedProjectiveVariety => {"a general point on ",TEX///$Y$///," (that is, a point on ",TEX///$Y$///," outside a certain proper Zariski closed subset)"}},
Outputs => {EmbeddedProjectiveVariety => {"the unique curve of the congruence ", TEX///$f$///, " that passes through ", TEX///$p$///}},
EXAMPLE {"X = cubicFourfold surface {3,4};", "f = detectCongruence(X,1);","C = f point ambient X;","member(C,f)","assert oo"},
SeeAlso => {detectCongruence, (member, EmbeddedProjectiveVariety, CongruenceOfCurves)}}

document {Key => {(map, CongruenceOfCurves)},
Headline => "compute the parameter space of a congruence",
Usage => "map f",
Inputs => {"f" => CongruenceOfCurves => {"a congruence of curves to a surface inside a variety ", TEX///$Y$///}},
Outputs => {RationalMap => {"a dominant map from ",TEX///$Y$///," to the parameter space of ",TEX///$f$///," whose general fibers are the curves of the congruence"}},
EXAMPLE {"S = PP_(ZZ/65521)[2,2];","Y = ambient S;","X = cubicFourfold S;","f = detectCongruence(X,1);","F = map f;","Q = target F","f;","p = point Y;","assert(f p == F^* F p)"},
SeeAlso => {detectCongruence}}

document {Key => {(member, EmbeddedProjectiveVariety, CongruenceOfCurves)},
Headline => "test membership in a congruence of curves",
Usage => "member(C,f)",
Inputs => {"C" => EmbeddedProjectiveVariety => {"a curve"}, "f" => CongruenceOfCurves},
Outputs => {Boolean => {"whether the curve ",TEX///$C$///," belongs to the congruence ", TEX///$f$///}},
SeeAlso => {(symbol SPACE, CongruenceOfCurves, EmbeddedProjectiveVariety)}}

undocumented{(toString, CongruenceOfCurves), (net, CongruenceOfCurves), (texMath, CongruenceOfCurves)}

document {Key => {detectCongruence, (detectCongruence, HodgeSpecialFourfold, ZZ), (detectCongruence, HodgeSpecialFourfold)},
Headline => "detect and return a congruence of secant curves to a surface",
PARA{"See ",TO (detectCongruence, CubicFourfold)," and ",TO (detectCongruence, GushelMukaiFourfold),"."}}

document {Key => {(detectCongruence, CubicFourfold, ZZ), (detectCongruence, CubicFourfold)},
Headline => "detect and return a congruence of (3e-1)-secant curves of degree e",
Usage => "detectCongruence X"|newline|"detectCongruence(X,e)",
Inputs => {"X" => CubicFourfold => {"containing a surface ", TEX///$S\subset\mathbb{P}^5$///}, "e" => ZZ => {"a positive integer (optional but recommended)"}},
Outputs => {CongruenceOfCurves => {"that is a function which takes a general point ", TEX///$p\in\mathbb{P}^5$///, " (that is, outside a certain proper Zariski closed subset of ",TEX///$\mathbb{P}^5$///,") and returns the unique rational curve of degree ", TEX///$e$///, ", ", TEX///$(3e-1)$///, "-secant to ", TEX///$S$///, ", and passing through ", TEX///$p$///, " (an error is thrown if such a curve does not exist or is not unique)"}},
EXAMPLE {"-- A general cubic fourfold of discriminant 26"|newline|"X = cubicFourfold(\"3-nodal septic scroll\",ZZ/33331);", "describe X", "f = detectCongruence(X,Verbose=>true);", "p := point ambient X -- random point on P^5", "C = f p; -- 5-secant conic to the surface", "assert(dim C == 1 and degree C == 2 and dim(C * surface X) == 0 and degree(C * surface X) == 5 and isSubset(p, C))"},
SeeAlso => {(detectCongruence, GushelMukaiFourfold, ZZ), coneOfLines}}

document {Key => {(detectCongruence, GushelMukaiFourfold, ZZ), (detectCongruence, GushelMukaiFourfold)},
Headline => "detect and return a congruence of (2e-1)-secant curves of degree e inside a del Pezzo fivefold",
Usage => "detectCongruence X"|newline|"detectCongruence(X,e)",
Inputs => {"X" => GushelMukaiFourfold => {"containing a surface ", TEX///$S\subset Y$///,", where ",TEX///$Y$///," denotes the unique del Pezzo fivefold containing the fourfold ",TEX///$X$///}, "e" => ZZ => {"a positive integer (optional but recommended)"}},
Outputs => {CongruenceOfCurves => {"that is a function which takes a general point ", TEX///$p\in Y$///, " (that is, a point on ",TEX///$Y$///," outside a certain proper Zariski closed subset) and returns the unique rational curve of degree ", TEX///$e$///, ", ", TEX///$(2e-1)$///, "-secant to ", TEX///$S$///, ", contained in ",TEX///$Y$///," and passing through ", TEX///$p$///, " (an error is thrown if such a curve does not exist or is not unique)"}},
EXAMPLE{"-- A GM fourfold of discriminant 20"|newline|"X = gushelMukaiFourfold(\"17\",ZZ/33331);", "describe X", "f = detectCongruence(X,Verbose=>true);", "Y = ambientFivefold X; -- del Pezzo fivefold containing X", "p := point Y -- random point on Y", "C = f p; -- 3-secant conic to the surface", "S = surface X;", "assert(dim C == 1 and degree C == 2 and dim(C*S) == 0 and degree(C*S) == 3 and isSubset(p,C) and isSubset(C,Y))"},
SeeAlso => {(detectCongruence, CubicFourfold, ZZ), coneOfLines}}

document {Key => {CubicFourfold},
Headline => "the class of all special cubic fourfolds",
PARA{"A cubic fourfold is a smooth cubic hypersurface in ", TEX///$\mathbb{P}^5$///, ". A cubic fourfold ", TEX///$X\subset \mathbb{P}^5$///, " is ", EM "special", " of discriminant ", TEX///$d>6$///, " if it contains an algebraic surface ", TEX///$S$///, ", and the discriminant of the saturated lattice spanned by ", TEX///$h^2$///, " and ", TEX///$[S]$///, " in ", TEX///$H^{2,2}(X,\mathbb{Z}):=H^4(X,\mathbb{Z})\cap H^2(\Omega_X^2)$///, " is ", TEX///$d$///, ", where ", TEX///$h$///, " denotes the class of a hyperplane section of ", TEX///$X$///, ". The set ", TEX///$\mathcal{C}_d$///, " of special cubic fourfolds of discriminant ", TEX///$d$///, " is either empty or an irreducible divisor inside the moduli space of cubic fourfolds ", TEX///$\mathcal{C}$///, ". Moreover, ", TEX///$\mathcal{C}_d\neq \emptyset$///, " if and only if ", TEX///$d>6$///, " and ", TEX///$d=$///, "0 or 2 (mod 6). For the general theory, see the papers ", HREF{"https://link.springer.com/article/10.1023/A:1001706324425", "Special cubic fourfolds"}, " and ", HREF{"http://imperium.lenin.ru/~kaledin/math/hasset.pdf", "Some rational cubic fourfolds"}, ", by B. Hassett."},
PARA{"An object of the class ", TO CubicFourfold, " is basically represented by a pair ", TEX///(S,X)///, ", where ", TEX///$X$///, " is a cubic fourfold and ", TEX///$S$///, " is a surface contained in ", TEX///$X$///, ". The surface ", TEX///$S$///, " is required to be smooth or with at most a finite number ", TEX///$n$///, " of non-normal nodes. This number ", TEX///$n$///, " (if known) can be specified manually using the option ", TT "NumNodes", ". The main constructor for the objects of the class is the function ", TO cubicFourfold,"."},
SeeAlso => {(discriminant,CubicFourfold)}}

undocumented{(describe, CubicFourfold)}

undocumented{NumNodes}

document {Key => {cubicFourfold, (cubicFourfold, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety), (cubicFourfold, Ideal, Ideal), (cubicFourfold, Ideal, RingElement), [cubicFourfold, NumNodes]},
Headline => "make a special cubic fourfold",
Usage => "cubicFourfold(S,X)"|newline|"cubicFourfold(S,X,NumNodes=>n)",
Inputs => {"S" => EmbeddedProjectiveVariety => {"an irreducible surface ", TEX///$S\subset\mathbb{P}^5$///, ", which has as singularities only a finite number ",TEX///$n\geq 0$///," of non-normal nodes (this number ",TEX///$n$///," should be passed with the option ", TT "NumNodes",", otherwise it is obtained using a probabilistic method)"}, "X" => EmbeddedProjectiveVariety => {"a smooth cubic fourfold ", TEX///$X\subset \mathbb{P}^5$///, " containing the surface ", TEX///$S$///}},
Outputs => {CubicFourfold => {"the special cubic fourfold corresponding to the pair ", TEX///$(S,X)$///}},
PARA{"In the example below, we define a cubic fourfold containing a rational scroll of degree 7 with 3 nodes."},
EXAMPLE {"K = ZZ/33331; x := gens ring PP_K^5;", "S = projectiveVariety ideal(x_0*x_2*x_3-2*x_1*x_2*x_3-x_1*x_3^2-x_2*x_3^2-x_0*x_1*x_4+2*x_1^2*x_4-x_1*x_2*x_4+x_2^2*x_4+2*x_0*x_3*x_4-x_1*x_3*x_4-x_1*x_4^2+x_1*x_3*x_5, x_1^2*x_3-4*x_1*x_2*x_3-x_0*x_3^2-3*x_1*x_3^2-2*x_2*x_3^2+2*x_0^2*x_4-9*x_0*x_1*x_4+11*x_1^2*x_4-x_0*x_2*x_4-2*x_1*x_2*x_4+2*x_2^2*x_4+12*x_0*x_3*x_4-7*x_1*x_3*x_4-4*x_3^2*x_4+x_0*x_4^2-6*x_1*x_4^2+4*x_2*x_4^2-2*x_3*x_4^2-2*x_4^3-x_0*x_1*x_5+x_1^2*x_5+2*x_1*x_2*x_5+3*x_0*x_3*x_5+2*x_1*x_3*x_5-x_3^2*x_5-x_0*x_4*x_5-4*x_1*x_4*x_5+3*x_2*x_4*x_5+2*x_3*x_4*x_5-x_1*x_5^2, x_0*x_1*x_3-7*x_1*x_2*x_3-3*x_0*x_3^2-4*x_1*x_3^2-3*x_2*x_3^2+x_3^3+3*x_0^2*x_4-14*x_0*x_1*x_4+17*x_1^2*x_4-x_0*x_2*x_4-3*x_1*x_2*x_4+3*x_2^2*x_4+19*x_0*x_3*x_4-9*x_1*x_3*x_4-x_2*x_3*x_4-6*x_3^2*x_4+x_0*x_4^2-9*x_1*x_4^2+6*x_2*x_4^2-3*x_3*x_4^2-3*x_4^3-2*x_0*x_1*x_5+2*x_1^2*x_5+4*x_1*x_2*x_5+5*x_0*x_3*x_5+4*x_1*x_3*x_5-2*x_3^2*x_5-2*x_0*x_4*x_5-7*x_1*x_4*x_5+5*x_2*x_4*x_5+3*x_3*x_4*x_5-2*x_1*x_5^2, x_0^2*x_3-12*x_1*x_2*x_3-6*x_0*x_3^2-6*x_1*x_3^2-5*x_2*x_3^2+2*x_3^3+5*x_0^2*x_4-24*x_0*x_1*x_4+29*x_1^2*x_4-x_0*x_2*x_4-5*x_1*x_2*x_4+5*x_2^2*x_4+32*x_0*x_3*x_4-14*x_1*x_3*x_4-2*x_2*x_3*x_4-10*x_3^2*x_4+x_0*x_4^2-15*x_1*x_4^2+10*x_2*x_4^2-5*x_3*x_4^2-5*x_4^3-3*x_0*x_1*x_5+3*x_1^2*x_5+6*x_1*x_2*x_5+8*x_0*x_3*x_5+7*x_1*x_3*x_5-3*x_3^2*x_5-3*x_0*x_4*x_5-11*x_1*x_4*x_5+8*x_2*x_4*x_5+5*x_3*x_4*x_5-3*x_1*x_5^2, x_1*x_2^2+6*x_1*x_2*x_3+2*x_0*x_3^2+3*x_1*x_3^2+2*x_2*x_3^2-x_3^3-3*x_0^2*x_4+12*x_0*x_1*x_4-14*x_1^2*x_4-2*x_2^2*x_4-15*x_0*x_3*x_4+6*x_1*x_3*x_4+x_2*x_3*x_4+5*x_3^2*x_4+x_0*x_4^2+8*x_1*x_4^2-5*x_2*x_4^2+2*x_3*x_4^2+2*x_4^3+x_0*x_1*x_5-2*x_1^2*x_5-4*x_1*x_2*x_5-4*x_0*x_3*x_5-3*x_1*x_3*x_5+2*x_3^2*x_5+2*x_0*x_4*x_5+7*x_1*x_4*x_5-4*x_2*x_4*x_5-2*x_3*x_4*x_5+2*x_1*x_5^2, x_0*x_2^2+10*x_1*x_2*x_3+3*x_0*x_3^2+5*x_1*x_3^2+4*x_2*x_3^2-x_3^3-5*x_0^2*x_4+19*x_0*x_1*x_4-22*x_1^2*x_4-x_0*x_2*x_4+3*x_1*x_2*x_4-4*x_2^2*x_4-24*x_0*x_3*x_4+9*x_1*x_3*x_4+x_2*x_3*x_4+8*x_3^2*x_4+2*x_0*x_4^2+11*x_1*x_4^2-7*x_2*x_4^2+4*x_3*x_4^2+3*x_4^3+2*x_0*x_1*x_5-4*x_1^2*x_5-7*x_1*x_2*x_5-7*x_0*x_3*x_5-5*x_1*x_3*x_5-x_2*x_3*x_5+3*x_3^2*x_5+4*x_0*x_4*x_5+12*x_1*x_4*x_5-7*x_2*x_4*x_5-3*x_3*x_4*x_5+4*x_1*x_5^2, x_1^2*x_2+17*x_1*x_2*x_3+6*x_0*x_3^2+9*x_1*x_3^2+7*x_2*x_3^2-2*x_3^3-9*x_0^2*x_4+36*x_0*x_1*x_4-44*x_1^2*x_4+3*x_0*x_2*x_4+5*x_1*x_2*x_4-7*x_2^2*x_4-47*x_0*x_3*x_4+21*x_1*x_3*x_4+2*x_2*x_3*x_4+16*x_3^2*x_4+24*x_1*x_4^2-16*x_2*x_4^2+7*x_3*x_4^2+7*x_4^3+3*x_0*x_1*x_5-6*x_1^2*x_5-9*x_1*x_2*x_5-12*x_0*x_3*x_5-8*x_1*x_3*x_5+5*x_3^2*x_5+5*x_0*x_4*x_5+19*x_1*x_4*x_5-12*x_2*x_4*x_5-7*x_3*x_4*x_5+5*x_1*x_5^2, x_0*x_1*x_2+29*x_1*x_2*x_3+11*x_0*x_3^2+15*x_1*x_3^2+12*x_2*x_3^2-4*x_3^3-16*x_0^2*x_4+62*x_0*x_1*x_4-74*x_1^2*x_4+5*x_0*x_2*x_4+9*x_1*x_2*x_4-12*x_2^2*x_4-80*x_0*x_3*x_4+35*x_1*x_3*x_4+4*x_2*x_3*x_4+27*x_3^2*x_4+40*x_1*x_4^2-27*x_2*x_4^2+12*x_3*x_4^2+12*x_4^3+5*x_0*x_1*x_5-10*x_1^2*x_5-16*x_1*x_2*x_5-21*x_0*x_3*x_5-14*x_1*x_3*x_5+9*x_3^2*x_5+9*x_0*x_4*x_5+33*x_1*x_4*x_5-21*x_2*x_4*x_5-12*x_3*x_4*x_5+9*x_1*x_5^2, x_0^2*x_2+49*x_1*x_2*x_3+19*x_0*x_3^2+25*x_1*x_3^2+20*x_2*x_3^2-7*x_3^3-28*x_0^2*x_4+106*x_0*x_1*x_4-124*x_1^2*x_4+8*x_0*x_2*x_4+16*x_1*x_2*x_4-20*x_2^2*x_4-134*x_0*x_3*x_4+58*x_1*x_3*x_4+7*x_2*x_3*x_4+45*x_3^2*x_4+66*x_1*x_4^2-45*x_2*x_4^2+20*x_3*x_4^2+20*x_4^3+9*x_0*x_1*x_5-18*x_1^2*x_5-28*x_1*x_2*x_5-37*x_0*x_3*x_5-23*x_1*x_3*x_5+16*x_3^2*x_5+16*x_0*x_4*x_5+57*x_1*x_4*x_5-36*x_2*x_4*x_5-20*x_3*x_4*x_5+16*x_1*x_5^2, x_1^3+47*x_1*x_2*x_3+18*x_0*x_3^2+23*x_1*x_3^2+19*x_2*x_3^2-7*x_3^3-24*x_0^2*x_4+97*x_0*x_1*x_4-117*x_1^2*x_4+8*x_0*x_2*x_4+16*x_1*x_2*x_4-19*x_2^2*x_4-127*x_0*x_3*x_4+54*x_1*x_3*x_4+7*x_2*x_3*x_4+42*x_3^2*x_4-x_0*x_4^2+62*x_1*x_4^2-42*x_2*x_4^2+19*x_3*x_4^2+19*x_4^3+9*x_0*x_1*x_5-16*x_1^2*x_5-25*x_1*x_2*x_5-33*x_0*x_3*x_5-23*x_1*x_3*x_5+14*x_3^2*x_5+14*x_0*x_4*x_5+51*x_1*x_4*x_5-33*x_2*x_4*x_5-19*x_3*x_4*x_5+14*x_1*x_5^2, x_0*x_1^2+79*x_1*x_2*x_3+29*x_0*x_3^2+40*x_1*x_3^2+32*x_2*x_3^2-11*x_3^3-41*x_0^2*x_4+164*x_0*x_1*x_4-196*x_1^2*x_4+14*x_0*x_2*x_4+26*x_1*x_2*x_4-32*x_2^2*x_4-214*x_0*x_3*x_4+92*x_1*x_3*x_4+11*x_2*x_3*x_4+71*x_3^2*x_4-2*x_0*x_4^2+105*x_1*x_4^2-71*x_2*x_4^2+32*x_3*x_4^2+32*x_4^3+14*x_0*x_1*x_5-26*x_1^2*x_5-41*x_1*x_2*x_5-55*x_0*x_3*x_5-38*x_1*x_3*x_5+23*x_3^2*x_5+23*x_0*x_4*x_5+85*x_1*x_4*x_5-55*x_2*x_4*x_5-32*x_3*x_4*x_5+23*x_1*x_5^2, x_0^2*x_1+133*x_1*x_2*x_3+48*x_0*x_3^2+68*x_1*x_3^2+54*x_2*x_3^2-18*x_3^3-70*x_0^2*x_4+278*x_0*x_1*x_4-330*x_1^2*x_4+24*x_0*x_2*x_4+44*x_1*x_2*x_4-54*x_2^2*x_4-361*x_0*x_3*x_4+156*x_1*x_3*x_4+18*x_2*x_3*x_4+120*x_3^2*x_4-4*x_0*x_4^2+177*x_1*x_4^2-120*x_2*x_4^2+54*x_3*x_4^2+54*x_4^3+23*x_0*x_1*x_5-44*x_1^2*x_5-69*x_1*x_2*x_5-93*x_0*x_3*x_5-63*x_1*x_3*x_5+39*x_3^2*x_5+39*x_0*x_4*x_5+144*x_1*x_4*x_5-93*x_2*x_4*x_5-54*x_3*x_4*x_5+39*x_1*x_5^2, x_0^3+224*x_1*x_2*x_3+80*x_0*x_3^2+115*x_1*x_3^2+91*x_2*x_3^2-30*x_3^3-119*x_0^2*x_4+470*x_0*x_1*x_4-555*x_1^2*x_4+41*x_0*x_2*x_4+75*x_1*x_2*x_4-91*x_2^2*x_4-608*x_0*x_3*x_4+263*x_1*x_3*x_4+30*x_2*x_3*x_4+202*x_3^2*x_4-8*x_0*x_4^2+297*x_1*x_4^2-202*x_2*x_4^2+91*x_3*x_4^2+91*x_4^3+39*x_0*x_1*x_5-76*x_1^2*x_5-118*x_1*x_2*x_5-158*x_0*x_3*x_5-105*x_1*x_3*x_5+67*x_3^2*x_5+68*x_0*x_4*x_5+245*x_1*x_4*x_5-158*x_2*x_4*x_5-91*x_3*x_4*x_5+67*x_1*x_5^2);", "X = projectiveVariety ideal(x_1^2*x_3+x_0*x_2*x_3-6*x_1*x_2*x_3-x_0*x_3^2-4*x_1*x_3^2-3*x_2*x_3^2+2*x_0^2*x_4-10*x_0*x_1*x_4+13*x_1^2*x_4-x_0*x_2*x_4-3*x_1*x_2*x_4+3*x_2^2*x_4+14*x_0*x_3*x_4-8*x_1*x_3*x_4-4*x_3^2*x_4+x_0*x_4^2-7*x_1*x_4^2+4*x_2*x_4^2-2*x_3*x_4^2-2*x_4^3-x_0*x_1*x_5+x_1^2*x_5+2*x_1*x_2*x_5+3*x_0*x_3*x_5+3*x_1*x_3*x_5-x_3^2*x_5-x_0*x_4*x_5-4*x_1*x_4*x_5+3*x_2*x_4*x_5+2*x_3*x_4*x_5-x_1*x_5^2);", "F = cubicFourfold(S,X,NumNodes=>3);", "describe F", "assert(F == X)"},
SeeAlso => {(cubicFourfold, EmbeddedProjectiveVariety), (cubicFourfold, String, Ring), specialFourfold}}

document {Key => {(cubicFourfold, EmbeddedProjectiveVariety), (cubicFourfold, Ideal)},
Headline => "random special cubic fourfold",
Usage => "cubicFourfold S"|newline|"cubicFourfold(S,NumNodes=>n)",
Inputs => {"S" => EmbeddedProjectiveVariety => {"an irreducible surface in ", TEX///$\mathbb{P}^5$///}},
Outputs => {CubicFourfold => {"a random cubic fourfold containing the given surface"}},
EXAMPLE {"-- quintic del Pezzo surface"|newline|"S = surface({3,4},ZZ/33331);", "X = cubicFourfold S;", "discriminant X"},
SeeAlso => {(cubicFourfold, String, Ring)}}

document {Key => {(cubicFourfold, String, Ring), (cubicFourfold, String)},
Headline => "random special cubic fourfold of a given type",
Usage => "cubicFourfold(n,K)
cubicFourfold n",
Inputs => {"n" => String => {"the name of some known type of cubic fourfolds"}, "K" => {"the coefficient ring"}},
Outputs => {CubicFourfold => {"a random special cubic fourfold of the indicated type over ",TT"K"}},
EXAMPLE {"X = cubicFourfold(\"3-nodal septic scroll\",ZZ/65521);", "describe X"},
SeeAlso => (cubicFourfold, EmbeddedProjectiveVariety)}

document {Key => {ambientFivefold, (ambientFivefold, HodgeSpecialFourfold)},
Headline => "get the ambient fivefold of the Hodge-special fourfold",
Usage => "ambientFivefold X",
Inputs => {"X" => HodgeSpecialFourfold},
Outputs => {EmbeddedProjectiveVariety => {"the ambient fivefold of ",TT"X"}},
EXAMPLE {"S = surface {4,5,1};", "V = random(3,S);", "X = V * random(2,S);", "F = specialFourfold(S,X,V);", "ambientFivefold F"},
PARA {"When ",TEX///$X$///," is a ",TO2{GushelMukaiFourfold,"GM fourfold"},", the ambient fivefold of ",TEX///$X$///," is a fivefold ",TEX///$Y\subset\mathbb{P}^8$///," of degree 5 such that ",TEX///$X\subset Y$///," is a quadric hypersurface. We have that the fourfold ",TEX///$X$///," is of ordinary type if and only if ",TEX///$Y$///," is smooth."},
EXAMPLE {
"X = specialFourfold(\"21\",ZZ/33331);",
"describe X",
"Y = ambientFivefold X;",
"isSubset(X,Y)",
"Y!"}}

document {Key => {(map, CubicFourfold)},
Headline => "associated cubic map",
Usage => "map X",
Inputs => {"X" => CubicFourfold => {"containing a surface ", TEX///$S\subset\mathbb{P}^5$///}},
Outputs => {LegacyRationalMap => {"the rational map from ", TEX///$\mathbb{P}^5$///, " defined by the linear system of cubics through ", TEX///$S$///}}}

document {Key => {(map, GushelMukaiFourfold)},
Headline => "associated quadratic map",
Usage => "map X",
Inputs => {"X" => GushelMukaiFourfold => {"containing a surface ", TEX///$S\subset Y$///, ", where ", TEX///$Y\subset\mathbb{P}^8$///, " is the unique del Pezzo fivefold containing ", TEX///$X$///}},
Outputs => {LegacyRationalMap => {"the rational map from ", TEX///$Y$///, " defined by the linear system of quadrics through ", TEX///$S$///}}}

document {Key => {surface, (surface, HodgeSpecialFourfold)},
Headline => "get the special surface contained in the fourfold",
Usage => "surface X",
Inputs => {"X" => HodgeSpecialFourfold},
Outputs => {EmbeddedProjectiveVariety => {"the special surface contained in the fourfold ",TT"X"}},
EXAMPLE {"X = specialFourfold \"quintic del Pezzo surface\";", "V = ambientFivefold X;", "S = surface X;", "assert isSubset(S,X)"},
SeeAlso => {(surface,List)}}

document {
Key => {(surface, List), (surface, VisibleList, Ring), (surface, VisibleList, Option), (surface, VisibleList, Ring, Option), (surface, VisibleList, Option, Option), (surface, VisibleList, Ring, Option, Option)},
Headline => "get a rational surface",
Usage => "surface {a,i,j,k,...}
surface {[a],m1,m2,...}
surface {[d1,d2],(m1,m1'),(m2,m2'),...}
surface(L,K)
surface(L,K,NumNodes=>n,ambient=>m)",
Inputs => {"L" => List => {"a plane representation of the surface, in one of the forms described below"}},
Outputs => {EmbeddedProjectiveVariety => {"the image of the corresponding rational map from ", TEX///$\mathbb{P}_K^2$///}},
PARA{"If ", TT"L = {a,i,j,k,...}", " is a list of nonnegative integers, the output is the image of the rational map defined by the linear system of curves of degree ",TEX///$a$///," in ",TEX///$\mathbb{P}_{K}^2$///," having ",TEX///$i$///," random base points of multiplicity 1, ",TEX///$j$///," random base points of multiplicity 2, ",TEX///$k$///," random base points of multiplicity 3, and so on until the last integer in the given list. The same surface is obtained by listing the multiplicities of the base points one by one after the degree enclosed in an array, as in ", TT"{[a],m1,m2,...}", "; here, and below, ", TT"n:m", " stands for ", TT"n", " base points of multiplicity ", TT"m", ", so that for instance ", TT"{[7],3:1,9:2}", " is the same as ", TT"{7,3,9}", "."},
PARA{"If ", TT"L = {[d1,d2],(m1,m1'),(m2,m2'),...}", ", the output is the image in ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, " of the map whose two components are defined by the linear systems of plane curves of degrees ", TT"d1", " and ", TT"d2", " having, at a general point for each pair ", TT"(m,m')", ", multiplicity ", TT"m", " and ", TT"m'", " respectively. It is checked that the image is a surface with the expected multidegree, which fails for instance if the map is not birational onto its image. The parametrization and the plane representation are remembered: the first is used to lift the surface to the cone over ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, " when constructing ", TO2{(verraFourfold, MultiprojectiveVariety),"Verra fourfolds"}, " containing it, and the second is shown by ", TO describe, " for these fourfolds."},
PARA{"If the coefficient ring ", TT"K", " is omitted, the default coefficient ring of ", TO PP, " is used if set, otherwise ", TT"ZZ/65521", ". With the option ", TT"ambient=>m", " the surface is projected from a general linear subspace into ", TEX///$\mathbb{P}^m$///, " (into ", TEX///$\mathbb{P}^n\times\mathbb{P}^m$///, " with ", TT"ambient=>{n,m}", ", whose default value is ", TT"{2,2}", " for surfaces in a product), and with the option ", TT"NumNodes=>n", " it is projected from ", TT"n", " general points on secant lines, so that it acquires ", TT"n", " nodes (this is not available for surfaces in a product)."},
EXAMPLE {
"S = surface {7,3,9};",
"coefficientRing S",
"T = surface({7,3,9},ZZ/33331);",
"X = cubicFourfold T;",
"coefficientRing X",
"describe X",
"T' = surface({[1,2],3:(0,1)},ZZ/33331) -- a sextic del Pezzo surface in PP^2 x PP^2",
"Y = verraFourfold T';",
"describe Y",
"surface({[1,2],3:(0,1)},ZZ/33331,ambient=>{2,3})"},
SeeAlso => {(legacyRationalMap,PolynomialRing,List),(gushelMukaiFourfold,Array,Array),(verraFourfold, MultiprojectiveVariety),(surface, VisibleList, GrassmannianVariety, VisibleList)}}

document {
Key => {(surface, VisibleList, GrassmannianVariety, VisibleList), (surface, VisibleList, GrassmannianVariety), (surface, VisibleList, GrassmannianVariety, VisibleList, Option), (surface, VisibleList, GrassmannianVariety, Option)},
Headline => "get a rational surface in a Grassmannian of lines",
Usage => "surface(L,G,(a,b))
surface(L,G)",
Inputs => {"L" => VisibleList => {"a linear system of plane curves, given as in ", TO2{(surface,List),"surface"}, ", that is, either ", TT"{e,i1,i2,...}", " or ", TT"{[e],m1,m2,...}"}, "G" => GrassmannianVariety => {"the Grassmannian ", TEX///$\mathbb{G}(1,n)$///, " of lines in ", TEX///$\mathbb{P}^n$///, ", with ", TEX///$n\geq 3$///}, "(a,b)" => VisibleList => {"a pair of nonnegative integers, the class ", TEX///$a\,\sigma_{n-1,n-3}+b\,\sigma_{n-2,n-2}$///, " of the surface; if omitted, ", TEX///$b=g+1$///, ", where ", TEX///$g$///, " is the sectional genus of the surface"}},
Outputs => {EmbeddedProjectiveVariety => {"a surface ", TEX///$S\subset\mathbb{G}(1,n)$///, " of the given class, which is the blow-up of the plane at the base points of ", TT"L", " embedded by the linear system ", TT"L"}},
PARA{"Here ", TEX///$a+b$///, " must be the degree of the surface, and ", TEX///$b$///, " is the number of lines of the surface contained in a general hyperplane of ", TEX///$\mathbb{P}^n$///, ". The Plücker coordinates ", TEX///$p_{0,1},\ldots,p_{0,n}$///, " of the map from the plane are taken among the curves of ", TT"L", " passing through ", TEX///$b$///, " additional points, and the other coordinates are obtained by solving the Plücker relations, which are linear in them. The additional points are general if ", TEX///$b>g$///, ", while if ", TEX///$b=g$///, " the last one is taken on the adjoint curve through the others, which requires curves of degree at least 4. For ", TEX///$0<b<g$///, " the additional points must be in special position, and a different construction is used: the surface is given by ", TEX///$n+1$///, " general sections ", TEX///$u_0,\ldots,u_n$///, " of the cokernel ", TEX///$E$///, " of a map ", TEX///$\varphi\colon\mathcal{O}(B_0)\to\mathcal{O}(B_1)\oplus\mathcal{O}(B_2)\oplus\mathcal{O}(B_3)$///, ", twisted down at the double base points of ", TT"L", ", and its Plücker coordinates are the minors ", TEX///$\det(\varphi,u_i,u_j)$///, ". The line bundles are chosen, as balanced as possible, so that ", TEX///$E$///, " has the required Chern classes, and the base points of multiplicity other than two are shared among the ", TEX///$B_k$///, "."},
PARA{"It is checked that the image is a surface with the expected degree, sectional genus, holomorphic and topological Euler characteristics, so that no curve is contracted, and that its class is the given one. With the option ", TT"Verbose=>true", " the main steps of the construction are shown. When ", TEX///$n=4$///, " and the surface spans at most a ", TEX///$\mathbb{P}^8$///, ", the function ", TO specialFourfold, " gives a random Gushel-Mukai fourfold containing it, see ", TO2{(gushelMukaiFourfold, EmbeddedProjectiveVariety),"gushelMukaiFourfold"}, "."},
EXAMPLE {"G = GG(ZZ/33331,1,4);", "S = surface({3,1},G,(5,3),Verbose=>true);", "X = specialFourfold S;", "describe X"},
SeeAlso => {(surface, List), (gushelMukaiFourfold, EmbeddedProjectiveVariety)}}

document {Key => {unirationalParametrization, (unirationalParametrization, CubicFourfold), (unirationalParametrization, CubicFourfold, EmbeddedProjectiveVariety), (unirationalParametrization, GushelMukaiFourfold), (unirationalParametrization, HodgeSpecialFourfold)},
Headline => "unirational parametrization",
Usage => "unirationalParametrization X",
Inputs => {"X" => CubicFourfold => {"or ", ofClass GushelMukaiFourfold, " of ordinary type"}},
Outputs => {RationalMap => {"a rational map of degree 2 from ",TEX///$\mathbb{P}^4$///," to ",TEX///$X$///}},
PARA{"The degree of the forms defining the returned map is 10 in the case of cubic fourfolds, and 14 in the case of GM fourfolds. For a GM fourfold ", TEX///$X$///, ", the map sends a point ", TEX///$p$///, " of the sigma-quadric surface of ", TEX///$X$///, ", together with a line through ", TEX///$p$///, " in the del Pezzo fivefold containing ", TEX///$X$///, ", to the second point of intersection of the line with ", TEX///$X$///, "."},
EXAMPLE {"K = ZZ/10000019; S = PP_K^(2,2); -- Veronese surface;", "X = cubicFourfold S;", "f = unirationalParametrization X;", "degreeSequence f", "degree(f,Strategy=>\"random point\")"},
EXAMPLE {"Y = gushelMukaiFourfold(\"cubic scroll\",ZZ/33331);", "g = unirationalParametrization Y;", "degreeSequence g"},
SeeAlso => {(parametrize, HodgeSpecialFourfold), (parametrize, MultiprojectiveVariety)}}

document {Key => {(parametrize, HodgeSpecialFourfold)},
Headline => "rational parametrization",
Usage => "parametrize X",
Inputs => {"X" => HodgeSpecialFourfold},
Outputs => {RationalMap => {"a birational map from a rational fourfold to ", TT "X"}},
PARA{"Some Hodge-special fourfolds are known to be rational. In this case, the function tries to obtain a birational map from ", TEX///$\mathbb{P}^4$///, " (or, e.g., from a quadric hypersurface in ", TEX///$\mathbb{P}^5$///, ") to the fourfold."},
EXAMPLE {"X = specialFourfold surface {3,4};", "phi = parametrize X;", "describe phi"},
EXAMPLE {"Y = specialFourfold \"tau-quadric\";", "psi = parametrize Y;", "describe psi"},
EXAMPLE {"Z = specialFourfold \"plane in PP^7\";", "eta = parametrize Z;", "describe eta"},
SeeAlso => {unirationalParametrization, (parametrize,MultiprojectiveVariety)}}

document {Key => {gushelFourfold, (gushelFourfold, GushelMukaiFourfold)},
Headline => "random fourfold of Gushel type containing the same surface",
Usage => "gushelFourfold X",
Inputs => {"X" => GushelMukaiFourfold => {"a fourfold of ordinary type, whose surface spans at most a ", TEX///$\mathbb{P}^7$///}},
Outputs => {GushelMukaiFourfold => {"a fourfold of Gushel type containing a surface isomorphic to the surface of ",TT"X"}},
PARA{"The surface of ", TT"X", " is contained in a linear section ", TEX///$M=\mathbb{G}(1,4)\cap\mathbb{P}^7$///, " of the ambient fivefold of ", TT"X", ". If ", TEX///$M$///, " is smooth, the output is a random quadric section of the cone over ", TEX///$M$///, " containing a general hyperplane section of the cone over the surface. A fourfold of Gushel type is returned unchanged."},
EXAMPLE {"X = specialFourfold \"GM-5\";", "singularLocus ambientFivefold X", "X' = gushelFourfold X;", "support singularLocus ambientFivefold X'"}}

document {Key => {associatedK3surface, [associatedK3surface, Strategy], building},
Headline => "K3 surface associated to a rational fourfold",
PARA{"See ",TO (associatedK3surface, CubicFourfold),", ",TO (associatedK3surface, GushelMukaiFourfold),", and ",TO (associatedK3surface, VerraFourfold),"."}}

document {Key => {(associatedK3surface, CubicFourfold)},
Headline => "K3 surface associated to a rational cubic fourfold",
Usage => "E = associatedK3surface X",
Inputs => {"X" => CubicFourfold => {"containing a surface ", TEX///$S\subset\mathbb{P}^5$///," that admits a ",TO2{CongruenceOfCurves,"congruence"}," of ",TEX///$(3e-1)$///,"-secant curves of degree ",TEX///$e$///}},
Outputs => {"E" => {"the (minimal) K3 surface associated to ",TEX///$X$///}},
Consequences => {{{TT"building E"," will return the following four objects:"}, UL{{"the dominant ",TO2{RationalMap,"rational map"}," ",TEX///$\mu:\mathbb{P}^5 \dashrightarrow W$///," defined by the linear system of hypersurfaces of degree ",TEX///$3e-1$///," having points of multiplicity ",TEX///$e$///," along ",TEX///$S$///,";"}, {"the ",TO2{EmbeddedProjectiveVariety,"surface"}," ",TEX///$U\subset W$///," determining the inverse map of the restriction of ",TEX///$\mu$///," to ",TEX///$X$///,";"}, {"the ",TO2{List,"list"}," of the exceptional curves on the surface ",TEX///$U$///,";"}, {"a ",TO2{RationalMap,"rational map"}," of degree 1 from the surface ",TEX///$U$///," to the minimal K3 surface ",TEX///$\widetilde{U}$///,"."}}}},
PARA {"For more details and notation, see the papers ",HREF{"https://arxiv.org/abs/1909.01263","Trisecant Flops, their associated K3 surfaces and the rationality of some Fano fourfolds"}," and ",HREF{"https://arxiv.org/abs/2204.11518","Explicit computations with cubic fourfolds, Gushel-Mukai fourfolds, and their associated K3 surfaces"},"."},
EXAMPLE {"X = cubicFourfold \"quartic scroll\";", "describe X", "E = associatedK3surface(X, Verbose=>true);", "describe X", "(mu,U,exCurves,f) = building E; ? mu", "assert(image f == E)"},
SeeAlso => {(associatedK3surface, GushelMukaiFourfold), detectCongruence, mirrorFourfold, (polarizedK3surface, DoublySpecialCubicFourfold)}}

document {Key => {(associatedK3surface, GushelMukaiFourfold)},
Headline => "K3 surface associated to a rational Gushel-Mukai fourfold",
Usage => "E = associatedK3surface X",
Inputs => {"X" => GushelMukaiFourfold => {"containing a surface ", TEX///$S\subset Y$///," that admits a ",TO2{CongruenceOfCurves,"congruence"}," of ",TEX///$(2e-1)$///,"-secant curves of degree ",TEX///$e$///," inside the ",TO2{ambientFivefold,"ambient fivefold"}," ",TEX///$Y$///," of the fourfold ",TEX///$X$///}},
Outputs => {"E" => {"the (minimal) K3 surface associated to ",TEX///$X$///}},
Consequences => {{{TT"building E"," will return the following four objects:"}, UL{{"the dominant ",TO2{RationalMap,"rational map"}," ",TEX///$\mu:Y\dashrightarrow W$///," defined by the linear system of hypersurfaces of degree ",TEX///$2e-1$///," having points of multiplicity ",TEX///$e$///," along ",TEX///$S$///,";"}, {"the ",TO2{EmbeddedProjectiveVariety,"surface"}," ",TEX///$U\subset W$///," determining the inverse map of the restriction of ",TEX///$\mu$///," to ",TEX///$X$///,";"}, {"the ",TO2{List,"list"}," of the exceptional curves on the surface ",TEX///$U$///,";"}, {"a ",TO2{RationalMap,"rational map"}," of degree 1 from the surface ",TEX///$U$///," to the minimal K3 surface ",TEX///$\widetilde{U}$///,"."}}}},
PARA {"For more details and notation, see the paper ",HREF{"https://arxiv.org/abs/2204.11518","Explicit computations with cubic fourfolds, Gushel-Mukai fourfolds, and their associated K3 surfaces"},"."},
EXAMPLE {"X = gushelMukaiFourfold \"tau-quadric\";", "describe X", "E = associatedK3surface(X, Verbose=>true);", "describe X", "(mu,U,exCurves,f) = building E; ? mu", "assert(image f == E)"},
SeeAlso => {(associatedK3surface, CubicFourfold), detectCongruence, mirrorFourfold, (polarizedK3surface, DoublySpecialCubicFourfold)}}

document {Key => {parametrizeFanoFourfold, (parametrizeFanoFourfold, EmbeddedProjectiveVariety), [parametrizeFanoFourfold,Strategy]},
Headline => "rational parametrization of a prime Fano fourfold of coindex at most 3",
Usage => "parametrize X
parametrizeFanoFourfold(X,Strategy=>...)",
Inputs => {"X" => EmbeddedProjectiveVariety => {"a prime Fano fourfold ",TEX///$X$///," of coindex at most 3 having degree ",TEX///$d$///," and genus ",TEX///$g$///," with ",TEX///$(d,g)\in\{(2,0),(4,1),(5,1),(12,7),(14,8),(16,9),(18,10)\}$///}},
Outputs => {RationalMap => {"a birational map from ",TEX///$\mathbb{P}^4$///," to ", TEX///$X$///}},
PARA{"This function is mainly based on results contained in the classical paper ",HREF{"https://link.springer.com/article/10.1007/BF02413916","Algebraic varieties with canonical curve sections"},", by L. Roth. In some examples, more strategies are available. For instance, if ",TEX///$X\subset\mathbb{P}^7$///," is a 4-dimensional linear section of ",TEX///$\mathbb{G}(1,4)\subset\mathbb{P}^9$///,", then by passing ",TT"Strategy=>1"," (which is the default choice) we get the inverse of the projection from the plane spanned by a conic contained in ",TEX///$X$///,"; while with ",TT"Strategy=>2"," we get the projection from the unique ",TEX///$\sigma_{2,2}$///,"-plane contained in ",TEX///$X$///," (Todd's result)."},
EXAMPLE {"K = ZZ/65521; X = GG_K(1,4) * random({{1},{1}},0_(GG_K(1,4)));","? X", "parametrizeFanoFourfold X"},
SeeAlso => {fanoFourfold,(parametrize,HodgeSpecialFourfold),unirationalParametrization,(parametrize,MultiprojectiveVariety)}}

document {Key => {fanoFourfold, (fanoFourfold,ZZ,ZZ), [fanoFourfold,CoefficientRing]},
Headline => "random prime Fano fourfold of coindex at most 3",
Usage => "fanoFourfold(d,g)
fanoFourfold(d,g,CoefficientRing=>K)",
Inputs => {{TT"(d,g)"," a pair of integers belonging to the set ",TEX///$\{(2,0),(3,1),(4,1),(5,1),(4,3),(6,4),(8,5),(10,6),(12,7),(14,8),(16,9),(18,10)\}$///}},
Outputs => {EmbeddedProjectiveVariety => {"a random prime Fano fourfold of coindex at most 3 having degree ",TEX///$d$///," and genus ",TEX///$g$///}},
EXAMPLE {"X = fanoFourfold(4,1);", "describe X", "parametrize X"},
SeeAlso => {parametrizeFanoFourfold}}

document {
Key => {(clean,HodgeSpecialFourfold)},
Headline => "clean the internal information of a fourfold",
Usage => "clean X",
Inputs => {"X" => HodgeSpecialFourfold},
Outputs => {HodgeSpecialFourfold => {"which is mathematically identical to ",TT"X",", but new to the system"}},
PARA{"This function is only useful for testing."},
EXAMPLE {"X = specialFourfold \"quartic scroll\"", "X' = clean X", "X === X'"}}

document {Key => {trisecantFlop},
Headline => "examples of trisecant flops",
Usage => "trisecantFlop i",
Inputs => {"i" => ZZ => {"an integer between 0 and 17"}},
Outputs => {{"the i-th example of birational map ",TEX///$X\dashrightarrow W$///," in accordance to the Table 1 in the paper ",HREF{"https://arxiv.org/abs/1909.01263","Trisecant Flops, their associated K3 surfaces and the rationality of some Fano fourfolds"},"."}},
PARA{"This function requires the package ",HREF{"https://github.com/giovannistagliano/TrisecantFlops","TrisecantFlops"},". If not present the user will be asked to automatically install the package."},
SeeAlso => {(specialFourfold, String, ZZ), (example, String)},
Caveat => {"This function may be deprecated in a future version. Consider importing examples with ", TO2{(store,String),"store"}, " and accessing them with ", TO example, " instead."}}
undocumented {(trisecantFlop,ZZ)}

document {Key => {(specialFourfold, String, ZZ)},
Headline => "load a prebuilt example of fourfold",
Usage => "specialFourfold(str,i)",
Inputs => {"str" => String => {"such as \"",TT"prebuilt-example-in-P5","\" or \"",TT"prebuilt-example-in-P7","\"."}, "i" => ZZ},
Outputs => {HodgeSpecialFourfold => {"the i-th example of fourfold in accordance with some classification (e.g., ",TT"specialFourfold(\"prebuilt-example-in-P5\",i)"," is the same as ",TO2{(source,RationalMap),"source"}," ",TO trisecantFlop,TT"(i)","."}},
PARA{"This function requires the package ",HREF{"https://github.com/giovannistagliano/TrisecantFlops","TrisecantFlops"},". If not present the user will be asked to automatically install the package."},
Caveat => {"This function may be deprecated in a future version. Consider importing examples with ", TO2{(store,String),"store"}, " and accessing them with ", TO example, " instead."},
SeeAlso => {trisecantFlop, (example, String)}}

undocumented {(random, HodgeSpecialFourfold), (symbol **, HodgeSpecialFourfold,Ring), (map, HodgeSpecialFourfold), (describe, HodgeSpecialFourfold)}

document {Key => {(gushelMukaiFourfold, Array, Array, String, Thing), (gushelMukaiFourfold, Array, Array), (gushelMukaiFourfold, Array, Array, String), (gushelMukaiFourfold, Array, Array, Thing)},
Headline => "construct GM fourfolds by gluing cubic or quartic scrolls to surfaces in PP^6",
Usage => "gushelMukaiFourfold(surface,curve)
gushelMukaiFourfold(surface,curve,scroll)
gushelMukaiFourfold(surface,curve,K)
gushelMukaiFourfold(surface,curve,scroll,K)",
Inputs => {"surface" => Array => {"an array of integers ",TT"[a,i,j,k,...]"," to indicate the rational surface ",TEX///$S\subset\mathbb{P}^6$///," constructed by ",TO2{(surface,List),"surface"},TT"({a,i,j,k,...},K,ambient=>6)"},
           "curve" => Array => {"an array of integers ",TT"[d,l,m,n,...]"," to indicate the plane representation of a curve ",TEX///$C$///," on the surface ",TEX///$S$///," (the command that constructs ",TEX///$C$///," is ",TT///S.cache#"takeCurve"(d,{l,m,n,...})///,")"},
           "scroll" => String => {"which can be either \"cubic scroll\" (the default value) or \"quartic scroll\", to indicate the type of scroll ",TEX///$B\subset\mathbb{P}^6$///," to be used; in the former case ",TEX///$B\simeq\mathbb{P}^1\times\mathbb{P}^2\subset\mathbb{P}^5\subset\mathbb{P}^6$///," while in the latter case ",TEX///$B\subset\mathbb{P}^6$///," is a generic projection of a rational normal quartic scroll of dimension 4 in ",TEX///$\mathbb{P}^7$///},
           "K" => {{"the coefficient ring (",TT"ZZ/65521"," is used by default)"}}},
Outputs => {GushelMukaiFourfold => {"a GM fourfold ",TEX///$X$///," containing the surface ",TEX///$\overline{\psi_{B}(S)}\subset\mathbb{G}(1,4)\subset\mathbb{P}^9$///,", where ",TEX///$B$///," is a scroll of the indicated type such that ",TEX///$C\subseteq S\cap B$///," and ",TEX///$\psi_{B}:\mathbb{P}^6\dashrightarrow\mathbb{G}(1,4)$///," is the birational map defined by ",TEX///$B$///}},
PARA {"From the returned fourfold ",TEX///$X$///,", with the following commands we obtain the surface ",TEX///$S$///,", the curve ",TEX///$C$///,", and the scroll ",TEX///$B$///," used in the construction: "},PARA{TT///(B,C) = X.cache#"Construction"; S = ambientVariety C;///},PARA{"Then the surface ",TEX///$\overline{\psi_{B}(S)}\subset\mathbb{G}(1,4)$///," can be constructed with "},PARA{TT///psi = rationalMap B; (psi S)%(image psi);///},
PARA {"In the following example we construct a GM fourfold containing the image via ",TEX///$\psi_B:\mathbb{P}^6\dashrightarrow\mathbb{G}(1,4)$///," of a quintic del Pezzo surface ",TEX///$S\subset\mathbb{P}^5\subset\mathbb{P}^6$///,", obtained as the image of the plane via the linear system of quartic curves with three general simple base points and two general double points, which cuts ",TEX///$B\simeq\mathbb{P}^1\times\mathbb{P}^2\subset\mathbb{P}^5\subset\mathbb{P}^6$///," along a rational normal quartic curve obtained as the image of a general conic passing through the two double points."},
EXAMPLE lines ///X = gushelMukaiFourfold([4, 3, 2],[2, 0, 2]);
describe X
(B,C) = X.cache#"Construction";
S = ambientVariety C;
C;
B;
assert(C == S * B)///,
References => UL{{"G. Staglianò, ",EM"Explicit computations with cubic fourfolds, Gushel-Mukai fourfolds, and their associated K3 surfaces",", available at ",HREF{"https://arxiv.org/abs/2204.11518","arXiv:2204.11518"}," (2022)."}},
SeeAlso => {(surface,VisibleList,Ring), GMtables}}

document {Key => {specialFourfold, (specialFourfold, EmbeddedProjectiveVariety), (specialFourfold, MultiprojectiveVariety), (specialFourfold, MultiprojectiveVariety, MultiprojectiveVariety), (specialFourfold, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety), (specialFourfold, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety), (specialFourfold, Ideal), (specialFourfold, Ideal, Ideal), (specialFourfold, Ideal, RingElement), (specialFourfold, String), (specialFourfold, String, Ring), [specialFourfold, NumNodes]},
Headline => "make a Hodge-special fourfold",
Usage => "specialFourfold(S,X,V)"|newline|"specialFourfold(S,X)"|newline|"specialFourfold S",
Inputs => {"S" => EmbeddedProjectiveVariety => {"an irreducible ",TO2{(surface,HodgeSpecialFourfold),"surface"}}, "X" => EmbeddedProjectiveVariety => {"a smooth fourfold ", TEX///$X$///, " containing the surface ", TEX///$S$///}, "V" => EmbeddedProjectiveVariety => {"optional, a ",TO2{ambientFivefold,"fivefold"}," where ",TT"X"," is a hypersurface"}},
Outputs => {HodgeSpecialFourfold => {"which corresponds to the pair ", TEX///$(S,X)$///}},
PARA{"This can also be used as a shortcut for ",TO cubicFourfold,", ",TO gushelMukaiFourfold,", and ",TO verraFourfold,"."},
PARA{"Hypersurfaces of bidegree ", TEX///$(2,2)$///, " in ", TEX///$\mathbb{P}^2\times\mathbb{P}^3$///, " are also recognized, given either in ", TEX///$\mathbb{P}^2\times\mathbb{P}^3$///, " or in ", TEX///$\mathbb{P}^{11}$///, " via the Segre embedding. For these fourfolds, ", TT"discriminant", " returns the opposite of the determinant of the intersection matrix of the lattice spanned by ", TEX///$h_1^2,h_1h_2,h_2^2,S$///, " in ", TEX///$H^4(X,\mathbb{Z})$///, ", where ", TEX///$h_1,h_2$///, " are the pullbacks of the hyperplane classes of ", TEX///$\mathbb{P}^2$///, " and ", TEX///$\mathbb{P}^3$///, ", as for ", TO2{(discriminant, VerraFourfold),"Verra fourfolds"}, ". If the surface is given by a plane representation (see ", TO (surface, List), "), ", TO parameterCount, " works as for ", TO2{(parameterCount, VerraFourfold),"Verra fourfolds"}, ", with the space ", TEX///$\mathbb{P}^{59}$///, " of hypersurfaces of bidegree ", TEX///$(2,2)$///, " in place of ", TEX///$\mathbb{P}^{45}$///, ". See also ", TO quadricFibrations, " and ", TO associatedHorikawaSurface, "."},
EXAMPLE {"S = surface {3,4};", "X = specialFourfold S -- a random cubic fourfold through S", "describe X", "Y = specialFourfold \"tau-quadric\" -- a random GM fourfold through a tau-quadric", "describe Y", "T = surface {3,2};", "Z = specialFourfold T -- a random c. i. of 3 quadrics through T", "describe Z", "U = surface({[1,2],2:(0,1)},ambient=>{2,3});", "W = specialFourfold U -- a random hypersurface of bidegree (2,2) in PP^2 x PP^3 through U", "describe W"},
SeeAlso => {cubicFourfold, gushelMukaiFourfold, verraFourfold}}

document {
Key => {Singular, [associatedK3surface, Singular], [associatedHorikawaSurface, Singular], [mirrorFourfold, Singular]},
Headline => "whether to transfer computation to Singular",
Usage => "Singular => true or false",
PARA{"This option allows you to transfer part of the computation to Singular."},
SeeAlso => {associatedK3surface}}

document {Key => {mirrorFourfold, (mirrorFourfold, CubicFourfold), (mirrorFourfold, GushelMukaiFourfold), (mirrorFourfold, VerraFourfold), (mirrorFourfold, HodgeSpecialFourfold), [mirrorFourfold, Strategy]},
Headline => "associated fourfold to a rational cubic, GM, or Verra fourfold",
Usage => "mirrorFourfold X",
Inputs => {"X" => CubicFourfold => {"or ", ofClass GushelMukaiFourfold, ", or ", ofClass VerraFourfold}},
Outputs => {HodgeSpecialFourfold => {"the fourfold ",TT"W"," containing the surface ",TT"U",", with the same notation as in the function ",TO associatedK3surface,"."}},
EXAMPLE {"X = specialFourfold(PP_(ZZ/65521)[2,2]);", "W = mirrorFourfold X;", "U = surface W;", "mirrorFourfold W", "(building associatedK3surface X)_1", "assert(oo === U)"},
EXAMPLE {"X' = specialFourfold \"tau-quadric\";", "W' = mirrorFourfold X';", "U' = surface W';", "mirrorFourfold W'", "(building associatedK3surface X')_1", "assert(oo === U')"},
SeeAlso => {associatedK3surface}}

document {Key => {(toExternalString, HodgeSpecialFourfold)},
Headline => "convert to a readable string",
Usage => "toExternalString X",
Inputs => {"X" => HodgeSpecialFourfold},
Outputs => {String => {"a string representation of ",TT "X",", which can be used, in conjunction with ",TO "value",", to read the object back into the program later"}},
PARA{"Besides the data needed to reconstruct ",TT"X",", the returned string also includes some internal data of ",TT"X","."},
EXAMPLE {"describe (X = specialFourfold \"tau-quadric\")", "str = toExternalString X;", "describe (value str)"},
SeeAlso => {(store, HodgeSpecialFourfold)}}

document {Key => {HodgeSpecialFourfold},
Headline => "the class of all Hodge-special fourfolds",
PARA{"An object of the class ", TO HodgeSpecialFourfold, " is basically represented by a pair ", TEX///(S,X)///, ", where ", TEX///$X$///, " is a fourfold and ", TEX///$S$///, " is a surface contained in ", TEX///$X$///,". Such objects are created by the function ",TO specialFourfold,"."},
SeeAlso => {specialFourfold, CubicFourfold, GushelMukaiFourfold, VerraFourfold}}

document {Key => {(check, ZZ, CongruenceOfCurves), (check, CongruenceOfCurves)},
Headline => "check that a congruence of curves is well-defined",
Usage => "check f"|newline|"check(n,f)",
Inputs => {"n" => ZZ => {"(optional with default value 5)"}, "f" => CongruenceOfCurves},
Outputs => {CongruenceOfCurves => {"the same object passed as input, but an error is thrown if the congruence fails when ",TO2{(symbol SPACE, CongruenceOfCurves, EmbeddedProjectiveVariety),"evaluated"}," on ",TT"n"," random points."}}}

undocumented {(symbol ?, HodgeSpecialFourfold, HodgeSpecialFourfold)}

document {Key => {VerraFourfold},
Headline => "the class of all special Verra fourfolds",
PARA{"A Verra fourfold is a double cover of ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, " branched along a divisor of bidegree ", TEX///$(2,2)$///, ". Equivalently, it is the intersection of the cone in ", TEX///$\mathbb{P}^9$///, " over the Segre embedding of ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, " in ", TEX///$\mathbb{P}^8$///, " with a quadric hypersurface not passing through the vertex of the cone; the double cover is induced by the projection from the vertex. A Verra fourfold is said to be ", EM"special", " if it contains a surface whose cohomology class ", EM"does not come", " from ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, "."},
PARA{"An object of the class ", TO VerraFourfold, " is basically represented by a pair ", TEX///(S,X)///, ", where ", TEX///$X$///, " is a Verra fourfold and ", TEX///$S$///, " is a surface contained in ", TEX///$X$///, ". The main constructor for the objects of the class is the function ", TO verraFourfold, ". The support for Verra fourfolds in this package is currently under development."},
SeeAlso => {verraFourfold, (discriminant, VerraFourfold), (parameterCount, VerraFourfold), doubleCover, coveringInvolution, branchDivisor, quadricFibrations, (associatedK3surface, VerraFourfold), (polarizedK3surface, VerraFourfold), (surface, List), discoverVerraFourfolds, HodgeSpecialFourfold}}

document {Key => {verraFourfold, (verraFourfold, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety), (verraFourfold, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety)},
Headline => "make a special Verra fourfold",
Usage => "verraFourfold(S,X)"|newline|"verraFourfold(S,X,V)",
Inputs => {"S" => EmbeddedProjectiveVariety => {"a smooth irreducible surface ", TEX///$S\subset\mathbb{P}^9$///}, "X" => EmbeddedProjectiveVariety => {"a smooth Verra fourfold ", TEX///$X\subset\mathbb{P}^9$///, ", that is, a quadric section of a cone over ", TEX///$\mathbb{P}^2\times\mathbb{P}^2\subset\mathbb{P}^8$///, " not passing through the vertex, which contains the surface ", TEX///$S$///}, "V" => EmbeddedProjectiveVariety => {"the cone containing ", TEX///$X$///, " (if not given, it is determined from the equations of ", TEX///$X$///, ")"}},
Outputs => {VerraFourfold => {"the special Verra fourfold corresponding to the pair ", TEX///$(S,X)$///}},
PARA{"The smoothness of ", TEX///$X$///, " is checked through the branch divisor of the double cover of ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, ", which is a hypersurface of bidegree ", TEX///$(2,2)$///, ". In characteristic 2, where this criterion does not apply, it is checked only if the value of the option ", TO2{InputCheck,"InputCheck"}, " is at least 3."},
PARA{"In the example below, we define a Verra fourfold containing a sextic del Pezzo surface, obtained as a linear section of the cone."},
EXAMPLE {"K = ZZ/33331;", "f = cone image segreEmbedding PP_K^{2,2}; -- projection from the vertex of the cone over PP^2 x PP^2", "V = source f;", "S = V * random({3:{1}},0_V);", "X = V * random(2,S);", "F = verraFourfold(S,X);", "describe F", "assert(F == X and ambientFivefold F == V)"},
SeeAlso => {(verraFourfold, MultiprojectiveVariety), specialFourfold}}

document {Key => {(verraFourfold, MultiprojectiveVariety)},
Headline => "random special Verra fourfold",
Usage => "verraFourfold S"|newline|"verraFourfold(S%Y)",
Inputs => {"S" => MultiprojectiveVariety => {"a surface in ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, ", or a surface in ", TEX///$\mathbb{P}^9$///, " which is a ", TO2{(symbol %,MultiprojectiveVariety,MultiprojectiveVariety),"subvariety"}, " of a cone ", TEX///$Y$///, " over ", TEX///$\mathbb{P}^2\times\mathbb{P}^2\subset\mathbb{P}^8$///}},
Outputs => {VerraFourfold => {"a random special Verra fourfold containing the given surface"}},
PARA{"If ", TEX///$S\subset\mathbb{P}^2\times\mathbb{P}^2$///, ", then ", TEX///$S$///, " is first lifted to a surface in the cone over the Segre embedding of ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, " which does not pass through the vertex and which is mapped birationally onto ", TEX///$S$///, " by the projection from the vertex. If a rational parametrization ", TEX///$\mathbb{P}^2\dashrightarrow S$///, " is known (for instance, if ", TEX///$S$///, " has been constructed with ", TO2{(surface, List),"surface"}, "), the lift is parametrized by the composition of the parametrization with the Segre embedding and by a general form with the same base locus; in particular, the lift is not contained in a hyperplane when ", TEX///$S$///, " is not linearly normal in its Segre embedding. Otherwise, the lift is a general hyperplane section of the cone over ", TEX///$S$///, ", and it is required that ", TEX///$S$///, " is contained in some hypersurface of bidegree ", TEX///$(2,2)$///, "."},
EXAMPLE {"-- cubic scroll in PP^2 x PP^2"|newline|"S = random({{1,1},{1,0}},0_(PP_(ZZ/33331)^{2,2}));", "X = verraFourfold S;", "describe X", "ambientFivefold X", "-- PP^2 embedded in PP^2 x PP^2 by the linear systems of lines and conics: its lift is the 3-uple Veronese surface"|newline|"Y = verraFourfold surface({[1,2]},ZZ/33331);", "surface Y"},
SeeAlso => {(symbol %,MultiprojectiveVariety,MultiprojectiveVariety)}}

document {Key => {(discriminant, VerraFourfold)},
Headline => "discriminant of a special Verra fourfold",
Usage => "discriminant X",
Inputs => {"X" => VerraFourfold},
Outputs => {ZZ => {"the opposite of the determinant of the intersection matrix of the lattice spanned by ", TEX///$h_1^2,h_1h_2,h_2^2,S$///, " in ", TEX///$H^4(X,\mathbb{Z})$///, ", where ", TEX///$h_1,h_2$///, " are the pullbacks of the hyperplane classes of the two factors of ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, " and ", TEX///$S$///, " is the surface contained in ", TEX///$X$///}},
PARA{"The intersection numbers of ", TEX///$S$///, " with ", TEX///$h_1^2,h_1h_2,h_2^2$///, " are computed using the two ", TO2{quadricFibrations,"quadric fibrations"}, " of ", TEX///$X$///, ", while ", TEX///$S^2$///, " is obtained from the double point formula. Writing ", TEX///$c = S\cdot h_1^2$///, ", ", TEX///$b = S\cdot h_1h_2$///, ", and ", TEX///$a = S\cdot h_2^2$///, ", the discriminant is equal to ", TEX///$4(2S^2-2ac-b^2)$///, "; in particular, it is divisible by 4. This calculation passes through the determination of the topological Euler characteristic of ", TEX///$S$///, ", which is obtained thanks to the functions ", TO EulerCharacteristic, " and ", TO Euler, " (the option ", TT "Algorithm", " allows you to select the method)."},
EXAMPLE {"X = verraFourfold random({{1,1},{1,0}},0_(PP_(ZZ/33331)^{2,2}));", "discriminant X", "describe X"},
SeeAlso => {VerraFourfold, quadricFibrations}}

document {Key => {doubleCover, (doubleCover, VerraFourfold), [doubleCover, Verify]},
Headline => "double cover of PP^2 x PP^2 given by a Verra fourfold",
Usage => "doubleCover X",
Inputs => {"X" => VerraFourfold},
Outputs => {RationalMap => {"the double cover ", TEX///$X\to\mathbb{P}^2\times\mathbb{P}^2$///, " induced by the projection from the vertex of the ", TO2{ambientFivefold,"cone"}, " containing ", TEX///$X$///}},
PARA{"With the option ", TT "Verify => true", " (the default), it is checked that the returned map is a morphism of degree 2."},
EXAMPLE {"X = verraFourfold random({{1,1},{1,0}},0_(PP_(ZZ/33331)^{2,2}));", "f = doubleCover X", "f surface X"},
SeeAlso => {coveringInvolution, branchDivisor, quadricFibrations}}

document {Key => {coveringInvolution, (coveringInvolution, VerraFourfold), [coveringInvolution, Verify]},
Headline => "covering involution of a Verra fourfold",
Usage => "coveringInvolution X",
Inputs => {"X" => VerraFourfold},
Outputs => {RationalMap => {"the automorphism ", TEX///$\iota:X\to X$///, " which exchanges the two sheets of the ", TO2{doubleCover,"double cover"}, " ", TEX///$X\to\mathbb{P}^2\times\mathbb{P}^2$///}},
PARA{"If ", TEX///$X = V\cap\{q=0\}$///, ", where ", TEX///$V$///, " is a cone over ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, " with vertex ", TEX///$p$///, ", then ", TEX///$\iota$///, " is the restriction of the linear map ", TEX///$x\mapsto q(p)\,x - (\partial_p q)(x)\,p$///, ", where ", TEX///$\partial_p q$///, " is the derivative of ", TEX///$q$///, " in the direction ", TEX///$p$///, ". With the option ", TT "Verify => true", " (the default), it is checked that the returned map is an involution of ", TEX///$X$///, "."},
EXAMPLE {"X = verraFourfold random({{1,1},{1,0}},0_(PP_(ZZ/33331)^{2,2}));", "iota = coveringInvolution X;", "assert(iota * iota == 1 and iota * doubleCover X == doubleCover X)", "S' = iota surface X;", "(surface X) * S'"},
SeeAlso => {doubleCover, branchDivisor, (conjugate, VerraFourfold)}}

document {Key => {(conjugate, VerraFourfold)},
Headline => "conjugate of a Verra fourfold",
Usage => "conjugate X",
Inputs => {"X" => VerraFourfold},
Outputs => {VerraFourfold => {"the special Verra fourfold corresponding to the pair ", TEX///$(\iota(S),X)$///, ", where ", TEX///$S$///, " is the surface contained in ", TEX///$X$///, " and ", TEX///$\iota$///, " is the ", TO2{coveringInvolution,"covering involution"}, " of ", TEX///$X$///}},
EXAMPLE {"X = verraFourfold random({{1,1},{1,0}},0_(PP_(ZZ/33331)^{2,2}));", "Y = conjugate X;", "assert(conjugate Y === X)", "(surface X) * (surface Y)"},
SeeAlso => {coveringInvolution}}

document {Key => {branchDivisor, (branchDivisor, VerraFourfold)},
Headline => "branch divisor of the double cover given by a Verra fourfold",
Usage => "branchDivisor X",
Inputs => {"X" => VerraFourfold},
Outputs => {MultiprojectiveVariety => {"the hypersurface ", TEX///$B\subset\mathbb{P}^2\times\mathbb{P}^2$///, " of bidegree ", TEX///$(2,2)$///, " along which the ", TO2{doubleCover,"double cover"}, " ", TEX///$X\to\mathbb{P}^2\times\mathbb{P}^2$///, " is branched"}},
PARA{"In characteristic different from 2, the fourfold ", TEX///$X$///, " is smooth if and only if ", TEX///$B$///, " is smooth."},
EXAMPLE {"X = verraFourfold random({{1,1},{1,0}},0_(PP_(ZZ/33331)^{2,2}));", "B = branchDivisor X", "degrees B", "dim singularLocus B"},
SeeAlso => {doubleCover, quadricFibrations}}

document {Key => {quadricFibrations, (quadricFibrations, VerraFourfold)},
Headline => "the two quadric fibrations of a Verra fourfold or of a hypersurface of bidegree (2,2) in P^2 x P^3",
Usage => "quadricFibrations X",
Inputs => {"X" => VerraFourfold => {"or a hypersurface of bidegree ", TEX///$(2,2)$///, " in ", TEX///$\mathbb{P}^2\times\mathbb{P}^3$///, " (see ", TO specialFourfold, ")"}},
Outputs => {Sequence => {"the two ", TO2{quadricFibration,"quadric fibrations"}, " of ", TEX///$X$///, ": for a Verra fourfold, the two maps ", TEX///$X\to\mathbb{P}^2$///, " obtained by composing the ", TO2{doubleCover,"double cover"}, " ", TEX///$X\to\mathbb{P}^2\times\mathbb{P}^2$///, " with the two projections; for a hypersurface of bidegree ", TEX///$(2,2)$///, ", the restrictions to ", TEX///$X$///, " of the two projections of ", TEX///$\mathbb{P}^2\times\mathbb{P}^3$///}},
PARA{"For a Verra fourfold, the fibers are quadric surfaces, and the discriminant loci, which are sextic curves, are computed directly from the equation of the ", TO2{branchDivisor,"branch divisor"}, "."},
PARA{"For a hypersurface ", TEX///$X\subset\mathbb{P}^2\times\mathbb{P}^3$///, " of bidegree ", TEX///$(2,2)$///, ", the fibers of the first projection ", TEX///$X\to\mathbb{P}^2$///, " are quadric surfaces and its discriminant locus is a curve of degree 8, while the fibers of the second projection ", TEX///$X\to\mathbb{P}^3$///, " are conics and its discriminant locus is a surface of degree 6. Both discriminant loci are computed directly from the equation of ", TEX///$X$///, "."},
EXAMPLE {"X = verraFourfold random({{1,1},{1,0}},0_(PP_(ZZ/33331)^{2,2}));", "(h1,h2) = quadricFibrations X;", "h1^* point target h1", "discriminant h1", "discriminant h2"},
EXAMPLE {"Y = specialFourfold surface({[1,2],2:(0,1)},ambient=>{2,3});", "(g1,g2) = quadricFibrations Y;", "g1^* point target g1", "g2^* point target g2", "discriminant g1", "discriminant g2"},
SeeAlso => {doubleCover, branchDivisor, (discriminant, VerraFourfold), (quadricFibration, VerraFourfold), quadricFibration}}

document {Key => {(quadricFibration, VerraFourfold), (quadricFibration, DoublySpecialCubicFourfold)},
Headline => "quadric fibration of a special fourfold determined by its surfaces",
Usage => "quadricFibration X",
Inputs => {"X" => VerraFourfold => {"or ", ofClass DoublySpecialCubicFourfold, " one of whose two surfaces is a plane"}},
Outputs => {QuadricFibration => {"a quadric surface fibration ", TEX///$X\dashrightarrow\mathbb{P}^2$///, " determined by the surfaces contained in ", TEX///$X$///, ", as explained below"}},
PARA{"If ", TEX///$X$///, " is a Verra fourfold containing a surface ", TEX///$S$///, ", the output is the one of the two ", TO2{quadricFibrations,"quadric fibrations"}, " of ", TEX///$X$///, " of which ", TEX///$S$///, " is a rational section. An error is raised if ", TEX///$S$///, " is not a rational section of any of them."},
PARA{"If ", TEX///$X$///, " is a doubly special cubic fourfold containing a plane ", TEX///$P$///, " and another surface ", TEX///$S$///, ", the output is the projection from ", TEX///$P$///, ", that is, the map defined by the linear system of hyperplanes through ", TEX///$P$///, ". The number of points in which ", TEX///$S$///, " meets the general fiber outside ", TEX///$P$///, " is also recorded: when it is 1, the surface ", TEX///$S$///, " is a rational section, and ", TO describe, " marks this with the symbol ★."},
EXAMPLE {"X = verraFourfold surface({[1,2]},ZZ/65521);", "h = quadricFibration X", "assert(h === first quadricFibrations X)", "(surface X) * h^* point target h -- a single point"},
EXAMPLE {"Y = specialFourfold surface((2,0,0),(1,0,0));", "surfaces Y", "g = quadricFibration Y", "g^* point target g", "discriminant g", "describe Y"},
SeeAlso => {quadricFibration, quadricFibrations, (associatedK3surface, VerraFourfold), DoublySpecialCubicFourfold}}

document {Key => {discoverVerraFourfolds, (discoverVerraFourfolds, ZZ, ZZ), [discoverVerraFourfolds, "MaxMultiplicity"], [discoverVerraFourfolds, "MaxDegree"], [discoverVerraFourfolds, "MaxTime"], [discoverVerraFourfolds, "File"], [discoverVerraFourfolds, "RationalSectionOnly"], [discoverVerraFourfolds, "SmoothSurfacesOnly"]},
Headline => "search for special Verra fourfolds containing rational surfaces",
Usage => "discoverVerraFourfolds(dmax,rmax)",
Inputs => {"dmax" => ZZ => {"the maximum degree of the plane curves"}, "rmax" => ZZ => {"the maximum number of base points"}},
Outputs => {List => {"the names in the ", TO2{localExamplesArchive,"local examples archive"}, " of the new special Verra fourfolds found"}},
PARA{"This function examines the plane representations ", TT"(D,M)", " of surfaces in ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, " (see ", TO (surface, List), ") with ", TT"D = (d1,d2)", ", ", TT"1 <= d1 <= d2 <= dmax", ", at most ", TT"rmax", " base points, and multiplicities at most the value of the option ", TT"\"MaxMultiplicity\"", " (default value 3). For each of them, it is checked whether the lift of the surface to the cone over ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, " (see ", TO (verraFourfold, MultiprojectiveVariety), ") is contained in a smooth Verra fourfold, and whether it is smooth enough to have the expected sectional genus. The plane representations are examined in order of increasing expected degree of the surface, and, if the option ", TT"\"MaxDegree\"", " is set to an integer ", TT"n", ", only those with expected degree at most ", TT"n", " are examined. The option ", TT"\"MaxTime\"", " (default value 300) is the maximum time in seconds for the examination of each plane representation."},
PARA{"The fourfolds found are compared, through some numerical invariants, with the Verra fourfolds already present in the ", TO2{localExamplesArchive,"local examples archive"}, ", and each new fourfold is added to the archive with ", TO2{(store, HodgeSpecialFourfold),"store"}, ". To save memory, the fourfolds are not kept during the search: if ", TT"L", " is the output, they can be retrieved with ", TO example, ", for instance ", TT"example(first L,4)", ". To start a new search from scratch, the Verra fourfolds in the archive can be removed with ", TT"delete(4,localExamplesArchive())", "."},
PARA{"With the option ", TT"\"RationalSectionOnly\" => true", ", only the plane representations for which the surface is a rational section of one of the two ", TO2{quadricFibrations,"quadric fibrations"}, " are examined, so that the fourfolds found are rational; this is decided by the plane representation alone, before any computation."},
PARA{"With the option ", TT"\"SmoothSurfacesOnly\" => true", " (the default), only the fourfolds containing a smooth surface are kept: the smoothness of the surface is deduced from its numerical invariants, which are compared with those of the blow-up of the plane at the base points."},
PARA{"If the option ", TT"\"File\"", " is set to a string ", TT"F", ", a summary of the search, with the construction and the description of each new fourfold, is written to the file ", TT"F.txt", ", which is updated whenever a new fourfold is found."},
SeeAlso => {(surface, List), localExamplesArchive, example}}

document {Key => {(associatedK3surface, VerraFourfold)},
Headline => "K3 surface associated to a rational Verra fourfold",
Usage => "E = associatedK3surface X",
Inputs => {"X" => VerraFourfold => {"containing a surface ", TEX///$S$///, " which is a rational section of one of the two ", TO2{quadricFibrations,"quadric fibrations"}, " of ", TEX///$X$///}},
Outputs => {"E" => {"the (minimal) K3 surface associated to ", TEX///$X$///}},
Consequences => {{{TT"building E"," will return the following four objects:"}, UL{{"the dominant ",TO2{RationalMap,"rational map"}," ",TEX///$\mu:V\dashrightarrow W$///," defined by the linear system of hypersurfaces of degree ",TEX///$d$///," of the ",TO2{ambientFivefold,"ambient fivefold"}," ",TEX///$V$///," containing ",TEX///$S$///," and having multiplicity ",TEX///$d-1$///," along the cone ",TEX///$D\subset V$///," over ",TEX///$\mathbb{P}^2\times L$///,", where ",TEX///$L$///," is a general line and the factors are ordered so that ",TEX///$S$///," is a section of the first quadric fibration;"}, {"the ",TO2{EmbeddedProjectiveVariety,"surface"}," ",TEX///$U\subset W$///," determining the inverse map of the restriction of ",TEX///$\mu$///," to ",TEX///$X$///,";"}, {"the ",TO2{List,"list"}," of the exceptional curves on the surface ",TEX///$U$///,";"}, {"a ",TO2{RationalMap,"rational map"}," of degree 1 from the surface ",TEX///$U$///," to the minimal K3 surface ",TEX///$\widetilde{U}$///,"."}}}},
PARA{"The degree ",TEX///$d$///," is the smallest one for which the general fiber of ",TEX///$\mu$///," is a line meeting ",TEX///$S$///," and ",TEX///$D$///," in one point each. For the lattice polarization of the K3 surface, see ",TO (polarizedK3surface, VerraFourfold),"."},
EXAMPLE {"X = verraFourfold surface({[1,2]},ZZ/65521);", "describe X", "E = associatedK3surface(X, Verbose=>true);", "describe X", "(mu,U,exCurves,f) = building E; ? mu", "assert(image f == E)"},
SeeAlso => {(polarizedK3surface, VerraFourfold), (associatedK3surface, CubicFourfold), mirrorFourfold, quadricFibrations}}

document {Key => {(polarizedK3surface, VerraFourfold)},
Headline => "polarized K3 surface associated to a rational Verra fourfold",
Usage => "E = polarizedK3surface X",
Inputs => {"X" => VerraFourfold => {"containing a surface ", TEX///$S$///, " which is a rational section of one of the two ", TO2{quadricFibrations,"quadric fibrations"}, " of ", TEX///$X$///}},
Outputs => {"E" => Nothing => {"the K3 surface associated to ", TEX///$X$///, ", together with a lattice polarization of rank 2"}},
PARA {"As for ", TO2{(polarizedK3surface, DoublySpecialCubicFourfold), "doubly special cubic fourfolds"}, ", the computation is done in two stages: the first call computes the K3 surface, as in ", TO (associatedK3surface, VerraFourfold), ", and the second one computes the lattice polarization."},
PARA {"The lattice is spanned by the hyperplane class of the K3 surface and by the class of a curve obtained from the surface ", TEX///$U$///, ": either a special curve found on ", TEX///$U$///, " during the first stage (strategy ", TT "\"SpecialCurve\"", ", the default, when such a curve is available), or the curve of genus 2 on ", TEX///$U$///, " corresponding to the preimage of a general line of ", TEX///$\mathbb{P}^2$///, " via the restriction to ", TEX///$S$///, " of the quadric fibration (strategy ", TT "\"Genus2Curve\"", "). The determinant of the lattice is compared with the opposite of the ", TO2{(discriminant, VerraFourfold), "discriminant"}, " of ", TEX///$X$///, ". The strategies for the first stage, and the way to combine them with those for the second stage, are the same as for doubly special cubic fourfolds, while the option ", TO FanoMapType, " is not available."},
EXAMPLE {"X = verraFourfold surface({[1,2]},ZZ/65521);", "E = polarizedK3surface(X, Verbose=>true)", "polarizedK3surface(E, Verbose=>true)", "latticePolarization E", "discriminant X"},
SeeAlso => {(associatedK3surface, VerraFourfold), (discriminant, VerraFourfold), (polarizedK3surface, DoublySpecialCubicFourfold)}}

document {Key => {(parameterCount, VerraFourfold)},
Headline => "count of parameters in the moduli space of Verra fourfolds",
Usage => "parameterCount X",
Inputs => {"X" => VerraFourfold => {"containing a surface ", TEX///$S$///}},
Outputs => {Sequence => {"an upper bound for the codimension in the moduli space of Verra fourfolds of the locus of fourfolds that contain a surface of the same family as ", TEX///$S$///, ", together with a triple of integers explained below"}},
PARA{"Let ", TEX///$Y$///, " be the ", TO2{ambientFivefold,"ambient fivefold"}, " of ", TEX///$X$///, ", that is, the cone over ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, " containing ", TEX///$X$///, ", whose quadric sections form a ", TEX///$\mathbb{P}^{45}$///, ". The moduli space of Verra fourfolds, of dimension 19, is the quotient of an open subset of this ", TEX///$\mathbb{P}^{45}$///, " by the automorphism group of ", TEX///$Y$///, ", and the loci considered here are invariant under this group, so that their codimensions in ", TEX///$\mathbb{P}^{45}$///, " and in the moduli space coincide."},
PARA{"If ", TEX///$S$///, " is the lift of a surface in ", TEX///$\mathbb{P}^2\times\mathbb{P}^2$///, " given by a plane representation (see ", TO (surface, List), "), the family is that of the surfaces in ", TEX///$Y$///, " with the same plane representation. Its dimension ", TEX///$n_1$///, " is computed from the tangent space to the space of plane representations with moving base points, and ", TEX///$n_2$///, " is the dimension of the tangent space at ", TEX///$S$///, " to the subfamily of surfaces contained in ", TEX///$X$///, ". The output is ", TEX///$45-(n_1+h^0(I_{S/Y}(2))-1-n_2)$///, ", together with the triple ", TEX///$(h^0(I_{S/Y}(2)), n_1, n_2)$///, ". This computation only involves linear algebra on the plane and takes a few seconds. One has ", TEX///$n_1\leq h^0(N_{S/Y})$///, " and ", TEX///$n_2\leq h^0(N_{S/X})$///, ", and in the examples computed so far the equalities hold."},
PARA{"Otherwise, the general method for ", TO2{(parameterCount, HodgeSpecialFourfold),"Hodge-special fourfolds"}, " is used: the family is the irreducible component of the Hilbert scheme of ", TEX///$Y$///, " containing ", TEX///$[S]$///, ", and the triple is ", TEX///$(h^0(I_{S/Y}(2)), h^0(N_{S/Y}), h^0(N_{S/X}))$///, ". This method, which may take a long time, can also be called with ", TT"parameterCount(new HodgeSpecialFourfold from X)", "."},
EXAMPLE {"X = verraFourfold surface({[1,2],3:(0,1)},ZZ/65521);", "parameterCount(X,Verbose=>true)", "describe X"},
SeeAlso => {(parameterCount, HodgeSpecialFourfold), (parameterCount, GushelMukaiFourfold), (discriminant, VerraFourfold), VerraFourfold}}

undocumented {(describe, VerraFourfold)}

document {Key => {associatedHorikawaSurface, [associatedHorikawaSurface, Strategy]},
Headline => "Horikawa surface associated to a hypersurface of bidegree (2,2) in P^2 x P^3 or to a rational complete intersection of three quadrics in P^7",
Usage => "E = associatedHorikawaSurface X",
Inputs => {"X" => HodgeSpecialFourfold => {"a hypersurface of bidegree ",TEX///$(2,2)$///," in ",TEX///$\mathbb{P}^2\times\mathbb{P}^3$///," containing a surface ",TEX///$S$///," which is a rational section of the quadric surface fibration over ",TEX///$\mathbb{P}^2$///,", or a complete intersection of three quadrics in ",TEX///$\mathbb{P}^7$///," containing a surface which admits a ",TO2{CongruenceOfCurves,"congruence"}," of secant curves, as explained below"}},
Outputs => {"E" => {"the Horikawa surface associated to ",TEX///$X$///}},
PARA {"For a hypersurface ",TEX///$X$///," of bidegree ",TEX///$(2,2)$///," in ",TEX///$\mathbb{P}^2\times\mathbb{P}^3$///," (see ",TO specialFourfold,"), no Fano map is used. The output is the double plane ",TEX///$Y=\{w^2=\det A(x)\}\subset\mathbb{P}(1,1,1,4)$///,", the canonical model of the Horikawa surface, where ",TEX///$A(x)$///," is the symmetric matrix of the quadric fibres. The output carries the lattice spanned by the classes ",TEX///$D=K_Y$///," and ",TEX///$A$///,", where ",TEX///$A$///," is the Plücker class of the lines through the point of ",TEX///$S$///," in the fibres; the lattice is shown by ",TO describe," (applied to ",TEX///$E$///," or to ",TEX///$X$///,"). Here ",TT"basis E"," returns a pair of curves ",TEX///$(C_D,C_A)$///,": ",TEX///$C_D$///," is the inverse image of a line of the plane and ",TEX///$C_A$///," is the curve of the lines through the point of ",TEX///$S$///," meeting a general line of ",TEX///$\mathbb{P}^3$///,". Moreover ",TT"map(E,a,b)"," is the rational map defined by the linear system ",TEX///$|aD+bA|$///,", and ",TT"E(a,b)"," is its image. For more details, see the paper ",HREF{"https://arxiv.org/abs/2612.36481","Rational surfaces in fourfolds of bidegree (2,2) and their associated double planes"},"."},
EXAMPLE {"X = specialFourfold surface({[1,2],3:(0,1)},ZZ/33331,ambient=>{2,3});", "E = associatedHorikawaSurface X;", "describe X"},
PARA {"The function applies also to a complete intersection ",TEX///$X$///," of three quadrics in ",TEX///$\mathbb{P}^7$///," containing a surface ",TEX///$S\subset Y$///," that admits a ",TO2{CongruenceOfCurves,"congruence"}," of ",TEX///$(2e-1)$///,"-secant curves of degree ",TEX///$e$///," inside the ",TO2{ambientFivefold,"ambient fivefold"}," ",TEX///$Y$///," of ",TEX///$X$///,". In this case the output is the minimal Horikawa surface, obtained as for ",TO associatedK3surface,", and ",TT"building E"," returns the following four objects:"},
UL{{"the dominant ",TO2{RationalMap,"rational map"}," ",TEX///$\mu:Y\dashrightarrow W$///," defined by the linear system of hypersurfaces of degree ",TEX///$2e-1$///," having points of multiplicity ",TEX///$e$///," along ",TEX///$S$///,";"}, {"the ",TO2{EmbeddedProjectiveVariety,"surface"}," ",TEX///$U\subset W$///," determining the inverse map of the restriction of ",TEX///$\mu$///," to ",TEX///$X$///,";"}, {"the ",TO2{List,"list"}," of the exceptional curves on the surface ",TEX///$U$///,";"}, {"a ",TO2{RationalMap,"rational map"}," of degree 1 from the surface ",TEX///$U$///," to the minimal Horikawa surface ",TEX///$\widetilde{U}$///,"."}},
PARA {"See also the paper ",HREF{"https://arxiv.org/abs/2312.01773","On complete intersections of three quadrics in P^7"},"."},
EXAMPLE {"X = specialFourfold random({5:{1}},0_(PP_(ZZ/33331)^7));", "describe X", "E = associatedHorikawaSurface(X, Verbose=>true);", "describe X", "(mu,U,exCurves,f) = building E; ? mu", "assert(image f == E)"},
SeeAlso => {associatedK3surface, detectCongruence}}

document {Key => {beauvilleMap},
Headline => "construction of Beauville for complete intersections of three quadrics in P^7",
Usage => "f = beauvilleMap X",
Inputs => {"X" => HodgeSpecialFourfold => {"a complete intersection of three quadrics in ", TEX///$\mathbb{P}^7$///}},
Outputs => {"f" => RationalMap => {"a birational map from ",TEX///$X$///," to a fourfold ",TEX///$Y\subset\mathbb{P}^2\times\mathbb{P}^5$///," whose first projection ",TEX///$Y\to\mathbb{P}^2$///," is a quadric surface bundle"}},
PARA{"Smooth intersections of three quadrics in ",TEX///$\mathbb{P}^7$///," are birational to quadric surface bundles over ",TEX///$\mathbb{P}^2$///," with discriminant curve of degree 8. This is a construction of Beauville; see e.g. Proposition 6 in the paper ",HREF{"https://www.intlpress.com/site/pub/files/_fulltext/journals/sdg/2017/0022/0001/SDG-2017-0022-0001-a009.pdf", "Intersections of three quadrics in P7"}, ", by B. Hassett, A. Pirutka, and Y. Tschinkel."},
EXAMPLE {"X = specialFourfold random({5:{1}},0_(PP_(ZZ/33331)^7));", "f = beauvilleMap X;", "Y = target f;", "inverse f;", "first projectionMaps target f;"}}

document {Key => {DoublySpecialCubicFourfold, (symbol &, EmbeddedProjectiveVariety, EmbeddedProjectiveVariety)},
Headline => "the class of all cubic fourfolds belonging to the intersection of two Hassett divisors",
PARA{"A cubic fourfold ", TEX///$X\subset \mathbb{P}^5$///, " is called ", EM "doubly special", " if it belongs to the intersection of two Hassett divisors ", TEX///$\mathcal{C}_{d_1} \cap \mathcal{C}_{d_2}$///, ". This means that the algebraic part of its middle cohomology, ", TEX///$H^{2,2}(X, \mathbb{Z})$///, ", has rank at least 3, containing the classes of two surfaces ", TEX///$S$///, " and ", TEX///$T$///, " which, together with the square of the hyperplane class ", TEX///$h^2$///, ", span a saturated lattice of rank 3."},
PARA{"An object of the class ", TO DoublySpecialCubicFourfold, " can be thought of as a triple ", TEX///$(S,T,X)$///, ", where ", TEX///$X$///, " is a cubic fourfold and ", TEX///$S, T$///, " are two surfaces contained in ", TEX///$X$///, ". Internally, it is represented as a nested structure, where the ", TO2{CubicFourfold, "cubic fourfold"}, " containing ", TEX///$S$///, " is built upon the ", TO2{CubicFourfold, "cubic fourfold"}, " containing ", TEX///$T$///, ". This nesting allows the object to inherit the functions and properties of the cubic fourfold containing ", TEX///$S$///, "."},
PARA{"Such an object is constructed using the operator ", TT "&", " to combine the two surfaces. Specifically, if ", TEX///$S$///, " and ", TEX///$T$///, " are two surfaces and ", TEX///$X$///, " is a cubic fourfold containing both, an object is created via the function ", TO specialFourfold, " (or equivalently ", TO cubicFourfold, ") as follows:"},
EXAMPLE {"K = ZZ/33331;", "S = PP_K^(2,2); -- the Veronese surface", "T = random({{2},{1},{1}}, sum(3, i -> point S)); -- a 3-secant quadric to S", "X = random(3, S + T);", "X = specialFourfold(S & T, X)", "surface X", "discriminant X"},
PARA{"If the second argument (the cubic fourfold) is omitted, the constructor will automatically provide a random cubic fourfold containing the union ", TEX///$S \cup T$///, ". A summary of the created fourfold ",TEX///$X$///," is provided by the function ", TT "describe", ", while the pair of surfaces ", TEX///$(S,T)$///, " defining the doubly special structure can be retrieved with the function ", TT "surfaces", "."},
EXAMPLE {"X = specialFourfold(S & T);", "describe X", "surfaces X"},
SeeAlso => {CubicFourfold, (polarizedK3surface, DoublySpecialCubicFourfold), surfaces, (quadricFibration, DoublySpecialCubicFourfold)}}

document {Key => {polarizedK3surface, (polarizedK3surface, DoublySpecialCubicFourfold), FanoMapType, [polarizedK3surface, FanoMapType], [polarizedK3surface, Strategy], latticePolarization},
Headline => "polarized K3 surface associated to a doubly special cubic fourfold",
Usage => "E = polarizedK3surface X",
Inputs => {"X" => DoublySpecialCubicFourfold => {"whose defining union of surfaces admits a ", TO2{CongruenceOfCurves, "congruence"}, " of curves"}},
Outputs => {"E" => {"the polarized K3 surface associated to ", TEX///$X$///}},
PARA {"At the first call, this function initializes a ", EM "container", " object: it computes the underlying ", TO2{EmbeddedProjectiveVariety, "projective surface"}, " but leaves the lattice polarization data empty to save time."},
PARA {"The full lattice data is computed and stored within the object only upon a second call. Once initialized, ", TO polarize, " can be used as a synonym (using default options)."},
PARA {"The following methods can be used to access the construction data of ", TEX///$E$///, ":"},
UL {{TT "building E", " -- returns the four construction objects as in ", TO (associatedK3surface, CubicFourfold), " (the Fano rational map ", TEX///$\mu$///, ", the non-minimal K3 surface ", TEX///$U$///, ", the exceptional curves on ", TEX///$U$///, " and the morphism ", TEX///$f: U \to E$///, " contracting them);"}, {TT "projectiveVariety E", " -- returns the underlying ", TO2{EmbeddedProjectiveVariety, "projective surface"}, ";"}, {TT "latticePolarization E", " -- returns the lattice data induced by the doubly special structure of ", TEX///$X$///, "."}},
PARA {"Optional inputs:"},
UL {{TO "Strategy", " -- provides instructions for each step. The first stage handles the construction of the non-minimal K3 surface ", TEX///$U$///, " by inverting the Fano map restricted to the cubic (via ", TT "\"Inverse\"", " or ", TT "\"Approximate\"", "), while the second computes the lattice data (common options include ", TT "\"Genus2Curve\"", ", ", TT "\"MapFromU\"", ", or ", TT "\"SpecialCurve\"", "). Both can be passed at once as a sequence, e.g., ", TT "Strategy => (\"Inverse\", \"Genus2Curve\")", ", or provided individually through nested calls."}, {TO "FanoMapType", " -- sets the Fano map to ", TT "\"Standard\"", " (default) or ", TT "\"P2xP2\"", ". Note that switching this type updates the global behavior of ", TEX///$X$///, " (e.g., affecting methods like ", TO mirrorFourfold, "), though previously computed data is preserved;"}, {TO "Verbose", " -- if set to ", TO true, ", provides feedback during the construction."}},
EXAMPLE {"S = random({3:{1}},0_(PP_(ZZ/65521)^5)); T = random S;", "X = specialFourfold(S & T);", "describe X", "polarizedK3surface(X, Verbose=>true)", "polarizedK3surface(X, Verbose=>true)", "describe X"},
PARA{"Here is another example."},
EXAMPLE {"X = specialFourfold surface((2,0,0),(1,0,0));", "describe X", "polarizedK3surface(X, Verbose=>true)", "polarizedK3surface(oo, Verbose=>true)", "latticePolarization oo", "describe X"},
SeeAlso => {DoublySpecialCubicFourfold, (associatedK3surface, CubicFourfold), (polarizedK3surface, VerraFourfold)}}

undocumented {(describe, DoublySpecialCubicFourfold), (check, DoublySpecialCubicFourfold), (clean, DoublySpecialCubicFourfold), (random, DoublySpecialCubicFourfold), (mirrorFourfold, DoublySpecialCubicFourfold), (associatedK3surface, DoublySpecialCubicFourfold)}

undocumented {(surface, VisibleList, VisibleList, Ring, Option), (surface, VisibleList, VisibleList, Option), (surface, VisibleList, VisibleList, Ring), (surface, VisibleList, VisibleList)}

document {Key => {surfaces, (surfaces, DoublySpecialCubicFourfold)},
Headline => "get the special surfaces contained in the cubic fourfold",
Usage => "surfaces X",
Inputs => {"X" => DoublySpecialCubicFourfold},
Outputs => {{"the two surfaces contained in the fourfold ",TT"X"}},
EXAMPLE {"X = specialFourfold \"DSCF-6\";", "surfaces X"},
SeeAlso => {(surface,HodgeSpecialFourfold)}}

document {Key => {swap, (swap, DoublySpecialCubicFourfold)},
Headline => "swap the order of the two special surfaces",
Usage => "swap X",
Inputs => {"X" => DoublySpecialCubicFourfold},
Outputs => {DoublySpecialCubicFourfold => {"the same fourfold with the order of the two surfaces reversed."}},
EXAMPLE {"S = random({3:{1}},0_(PP_(ZZ/65521)^5));", "T = random S;", "X = specialFourfold (S & T);", "surfaces X", "Y = swap X;", "surfaces Y", "assert(X == Y)"},
SeeAlso => {surfaces}}

exampleIfEmptyArchive = L -> if not(isDirectory examplesPath and any(readDirectory examplesPath, f -> match("\\.dat$",f))) then EXAMPLE L else EXAMPLE PRE concatenate apply(#L, i -> "i" | (toString(i+1)) | " : " | L#i | newline | newline);

document {Key => {example, (example, String), (example, ZZ), (example, String, ZZ), (example, ZZ, ZZ)},
Headline => "retrieve a stored fourfold example",
Usage => "example name"|newline|"example(name,n)",
Inputs => {"name" => String => {"the name assigned when the example was stored"}, "n" => ZZ => {"an optional integer indicating the type of fourfold"}},
Outputs => {HodgeSpecialFourfold => {"a fourfold previously stored with ",TO2{(store,HodgeSpecialFourfold,String),"store"},"."}},
PARA {"This function retrieves a fourfold previously stored with ",TO2{(store,HodgeSpecialFourfold,String),"store"},TT"(X,name)",". The local archive of stored examples may be inspected and managed through ",TO localExamplesArchive,TT"()","."},
PARA {"The optional argument ",TT"n"," is only needed when the same name is used by stored examples of different fourfold types. Its values correspond to the following fourfold types: doubly special cubic fourfolds (",TEX///$n=0$///,"), cubic fourfolds (",TEX///$n=1$///,"), Gushel-Mukai fourfolds (",TEX///$n=2$///,"), intersections of three quadrics in ",TEX///$\mathbb{P}^7$///," (",TEX///$n=3$///,"), Verra fourfolds (",TEX///$n=4$///,"), hypersurfaces of bidegree ",TEX///$(2,2)$///," in ",TEX///$\mathbb{P}^2\times\mathbb{P}^3$///," (",TEX///$n=5$///,"), and other Hodge-special fourfolds (",TEX///$n=6$///,")."},
exampleIfEmptyArchive {"X = specialFourfold \"DSCF-1\";","name = store X","X' = example name;","assert(describe X == describe X')"},
PARA {"To suppress the informative messages displayed while loading an example, use the option ",TT"Verbose=>false","."},
SeeAlso => {(store, HodgeSpecialFourfold, String), (toExternalString, HodgeSpecialFourfold), localExamplesArchive}}

document {Key => {(store, HodgeSpecialFourfold, String), (store, HodgeSpecialFourfold, ZZ), (store, HodgeSpecialFourfold)},
Headline => "store a fourfold example",
Usage => "store(X,name)"|newline|"store X",
Inputs => {"X" => HodgeSpecialFourfold,"name" => String => {"an optional name for the example"}},
Outputs => {String => {"the name assigned to the stored example"}},
PARA {"This function stores the fourfold ",TT"X"," so that it can later be retrieved with ",TO2{(example,String),"example"},TT"(name)",". When no name is specified, one is chosen automatically. Examples are created via ",TO2{(toExternalString,HodgeSpecialFourfold),"toExternalString"}," and stored in the directory '",TO2{applicationDirectory,TT"applicationDirectory/"},TT"SpecialFanoFourfoldsExamples/","'. The local archive may be inspected and managed through ",TO localExamplesArchive,TT"()",". Stored examples persist across Macaulay2 sessions and preserve some previously computed internal data of the original fourfold."},
exampleIfEmptyArchive {"X = specialFourfold random({3:{1}},0_(PP_(ZZ/65521)^5));","name = store X;","X' = example name;","assert(describe X == describe X')"},
SeeAlso => {(example, String), (store, String), (toExternalString, HodgeSpecialFourfold), localExamplesArchive}}

document {Key => {localExamplesArchive},
Headline => "access and manage the local examples archive",
Usage => "A = localExamplesArchive()",
Inputs => {}, Outputs => {},
PARA {"This function returns an object, denoted below by ",TT"A",", representing the local archive of stored fourfold examples. Examples are typically added to the archive with ",TO2{(store,HodgeSpecialFourfold),"store"}," and retrieved with ",TO example,". Examples are stored in the directory '",TO2{applicationDirectory,TT"applicationDirectory/"},TT"SpecialFanoFourfoldsExamples/","'. When displayed, the object provides an overview of the examples currently available, grouped by fourfold type, and of those already loaded in memory."},
PARA {"For a quick reference, ",TT"? A"," prints a summary of the main commands for managing the archive, together with the numbering of the fourfold types used by ",TO example,". Besides the commands described below, the summary lists ",TT"A_n",", which returns the names of the stored examples of type ",TT"n","; ",TT"isMember(X,A)",", which tests whether a fourfold ",TT"X"," loaded from the archive is still stored there; ",TT"diff(X,A)",", which shows the differences between such a fourfold and its stored version, for instance the data computed after loading it; and ",TT"show A",", which displays the creation times and file sizes of the stored examples."},
PARA {"All examples currently available in the local examples archive may be exported with ",TT"export A",". This writes to the current directory a timestamped archive ",TT"ExamplesSFF_YYYY-MM-DD_hh-mm.tar.gz"," and returns its name. The exported archive also contains a file ",TT"welcome.m2",", which is run when the archive is imported: it displays the creation date of the archive and checks that the installed version of the package is recent enough for its examples."},
PARA {"An archive ",TT"f"," may be imported with ",TT"importFrom(f,A)",", or equivalently with ",TT"store f",". Here ",TT"f"," is the name of a local .tar.gz file (the extension may be omitted), a URL pointing to such a file, or the special string ",TT"\"@\"",", which refers to the archive in the author's GitHub repository; remote archives are first downloaded. By default, importing an archive replaces the current contents of the local examples archive. To add the examples of a local archive to those already present instead, use ",TT"importFrom(f,A,KeepFiles=>true)",": an error is raised, and nothing is imported, if some example of the archive already exists in the local archive. This option is not available for remote archives."},
PARA {"Examples may be removed from the local archive with ",TT"delete(X,A)",", ",TT"delete(name,n,A)",", or ",TT"delete(n,A)",". The latter deletes all examples of fourfold type ",TT"n",". The whole local examples archive may be cleared with ",TT"clean A","."},
exampleIfEmptyArchive {"A = localExamplesArchive()","? A","clean A","X = cubicFourfold \"quartic scroll\";","scan(4,i -> store(X,i)) -- storing four copies of X with numeric names","A","A_1 -- names of the stored cubic fourfolds","(X1,X2,X3) = (example 1,example 2,example 3); -- loading some of the examples","A","store X2 -- updating a loaded example","name = store specialFourfold(surface((4,6,1),(1,2,0)));","A","Y = example(name,Verbose=>false); -- loading another example","A","archive = export A","delete(X2,A) -- deleting a loaded example","importFrom(archive,A)","clean A","importFrom(archive,A,KeepFiles=>true)"},
SeeAlso => {(store, HodgeSpecialFourfold), (example, String), (store, String), (texTables, ZZ), updatePackage}}

document {Key => {(store, String)},
Headline => "import archives of examples",
Usage => "store f"|newline|"importFrom(f,localExamplesArchive())"|newline|"importFrom(f,localExamplesArchive(),KeepFiles=>true)",
Inputs => {"f" => String => {"a .tar.gz archive containing fourfold examples (or a URL pointing to such an archive)"}},
Outputs => {},
PARA {"This function imports examples into the local archive represented by ",TO localExamplesArchive,TT"()",". The argument ",TT"f"," may be a local .tar.gz archive, a URL pointing to such an archive, or the special string ",TT"\"@\""," referring to the author's GitHub repository of examples."},
PARA {"By default, the imported archive replaces the current contents of the local examples archive, and its file ",TT"welcome.m2",", if any, is run; for the archives created with ",TT"export localExamplesArchive()",", this file displays the creation date of the archive and checks that the installed version of the package is recent enough for its examples. To add the examples of a local archive to those already present instead, use ",TT"importFrom(f,localExamplesArchive(),KeepFiles=>true)",": an error is raised, and nothing is imported, if some example of the archive already exists in the local archive. This option is not available for remote archives."},
SeeAlso => {localExamplesArchive, (store, HodgeSpecialFourfold), (example, String)}}

document {Key => {texTables, (texTables, List), [texTables, KeepFiles], [texTables, FileName]},
Headline => "generate summary tables for collections of fourfolds",
Usage => "texTables L",
Inputs => {"L" => List => {"of Hodge-special fourfolds"}},
Outputs => {Sequence => {"a pair ", TEX///$(L',L'')$///, " where ", TEX///$L'$///, " is a reordering of the input list and ", TEX///$L''$///, " is the subsequence corresponding to the examples appearing in the K3 table; both are ordered according to the rows of the corresponding tables"}},
PARA {"This function generates two PDF tables summarizing the data available for the fourfolds in ", TEX///$L$///, ". Each row corresponds to one example."},
PARA {"The first table collects general information such as discriminants, Noether-Lefschetz loci, parameter counts and construction data. Some data may be computed during table generation, while more advanced information is included only when already available in the cache of the corresponding example."},
PARA {"The second table is restricted to examples for which an associated K3 surface can be constructed. In addition to the fourfold data, the rows may include information on the associated K3 surfaces whenever such data has already been computed through methods such as ", TO associatedK3surface, " or ", TO polarizedK3surface, "."},
PARA {"Optional inputs:"},
UL {{TO "KeepFiles", " -- if set to ", TO true, ", preserves the intermediate ", TT ".tex", " files used to generate the PDF tables;"}, {TO "FileName", " -- specifies a common prefix for the generated files."}},
PARA {"For advanced customization, see the internal method ", TT"texTableRaw", "."},
SeeAlso => {(texTables, ZZ), associatedK3surface, polarizedK3surface}}

document {Key => {(texTables, ZZ)},
Headline => "generate summary tables from archived examples",
Usage => "texTables n"|newline|"texTables(n,localExamplesArchive())",
Inputs => {"n" => ZZ => {"an integer between 0 and 6 specifying a type of fourfold"}},
Outputs => {Sequence => {"the output of ", TO texTables, " applied to all examples of the specified type currently available in the local examples archive"}},
PARA {"This method retrieves all examples of the specified type currently available in the local examples archive managed through ",TO localExamplesArchive,TT"()"," and generates summary tables for them."},
PARA {"The correspondence between values of ", TT"n", " and fourfold types is as follows: 0 for doubly special cubic fourfolds, 1 for cubic fourfolds, 2 for Gushel-Mukai fourfolds, 3 for intersections of three quadrics in ", TEX///$\mathbb P^7$///, ", 4 for Verra fourfolds, 5 for hypersurfaces of bidegree ", TEX///$(2,2)$///, " in ", TEX///$\mathbb P^2\times\mathbb P^3$///, ", and 6 for other Hodge-special fourfold examples."},
if findProgram("pdflatex", RaiseError => false) =!= null
then exampleIfEmptyArchive {"X = cubicFourfold surface((2,0),(1,0));",
"parameterCount X; polarizedK3surface polarizedK3surface X; -- compute and cache some data for X",
"store X; -- store X in the local examples archive",
"store X; -- store a second copy of X under a different name",
"texTables(0,Verbose=>true,KeepFiles=>true,OpenPDF=>false,FileName=>\"myTable\"); -- generate tables from all stored DSCF examples",
"get \"myTableK3.tex\""}
else PRE ///
i1 : X = cubicFourfold surface((2,0),(1,0));

i2 : parameterCount X; polarizedK3surface polarizedK3surface X; -- compute and cache some data for X

i3 : store X; -- store X in the local examples archive

i4 : store X; -- store a second copy of X under a different name

i5 : texTables(0,Verbose=>true,KeepFiles=>true,OpenPDF=>true,FileName=>"myTable"); -- generate tables from all stored DSCF examples
///,
SeeAlso => {texTables, (store, String), example, localExamplesArchive}}

undocumented{(texTables, Nothing)}

document {Key => {OpenPDF, [texTables, OpenPDF]},
Headline => "whether to open the PDF tables",
Usage => "OpenPDF => true or false",
PARA{"If set to ", TO true, ", opens the PDF tables generated by ", TO texTables, "."},
SeeAlso => {texTables}}

document {Key => {updatePackage, (updatePackage, String), (updatePackage, String, String, List)},
Headline => "update SpecialFanoFourfolds and related packages",
Usage => "updatePackage dir",
Inputs => {"dir" => String => {"directory where the package files will be downloaded; use ", TT "\"\"", " for the current directory"}}, Outputs => {},
PARA {"This function downloads the latest development versions of the ", TT "SpecialFanoFourfolds", " package and related packages from the Macaulay2 source repository into the specified directory. Additional arguments may be used to specify a different source URL and the list of packages to be updated."}}
